module Pinball.Svg exposing (viewCanvas)

import Html exposing (Html)
import Html.Attributes
import Pinball.Physics exposing (plungerBallY, plungerBottomY, plungerDividerX, plungerLaneCenterX, solveElbow)
import Pinball.Types
    exposing
        ( Ball
        , BallState(..)
        , BoardLightMode(..)
        , Flipper
        , Floater
        , LightRing
        , MascotBumper
        , Mode(..)
        , Model
        , Particle
        , Playfield
        , PopBumper
        , Rail
        , Rollover
        , Side(..)
        , Spinner
        , Target
        , Tunnel
        , clampFloat
        , easeOutCubic
        , plungerLaneWidth
        )
import Svg exposing (Svg, circle, defs, g, line, path, polygon, polyline, radialGradient, rect, stop, svg, text_)
import Svg.Attributes as SA


colGold : String
colGold =
    "var(--gold, #e69500)"


colGoldBright : String
colGoldBright =
    "var(--gold-bright, #ffd84a)"


colAccent : String
colAccent =
    "var(--accent, #9a5600)"


colInk : String
colInk =
    "var(--ink, #1f1409)"


colInkMuted : String
colInkMuted =
    "var(--ink-muted, #614930)"


colInkSubtle : String
colInkSubtle =
    "var(--ink-subtle, #7e6346)"


colBorderStrong : String
colBorderStrong =
    "var(--border-strong, #b99969)"


colSurface : String
colSurface =
    "var(--surface, #fffdf7)"


colPaneHeader : String
colPaneHeader =
    "var(--pane-header, #f3ead6)"


colLampGlow : String
colLampGlow =
    "var(--lamp-glow, rgba(230, 149, 0, 0.45))"


colHousing : String
colHousing =
    "#15100b"


colSocket : String
colSocket =
    "#281f16"


colHardwareRim : String
colHardwareRim =
    "#473828"


colOutlineDark : String
colOutlineDark =
    "#0a0704"


colSpecular : String
colSpecular =
    "#fffdf5"


type alias LightPalette =
    { primary : String
    , bright : String
    , soft : String
    }


lightPalette : BoardLightMode -> Float -> LightPalette
lightPalette mode nowMs =
    case mode of
        LightAmber ->
            { primary = "#e69500"
            , bright = "#ffd84a"
            , soft = "rgba(230, 149, 0, 0.24)"
            }

        LightCyan ->
            { primary = "#00b8d9"
            , bright = "#7ff5ff"
            , soft = "rgba(0, 184, 217, 0.24)"
            }

        LightEmerald ->
            { primary = "#18c97a"
            , bright = "#7affbe"
            , soft = "rgba(24, 201, 122, 0.24)"
            }

        LightMagenta ->
            { primary = "#e040c8"
            , bright = "#ff9cf0"
            , soft = "rgba(224, 64, 200, 0.24)"
            }

        LightHyper ->
            let
                hue =
                    modBy 360 (round (nowMs * 0.16))

                hStr =
                    String.fromInt hue
            in
            { primary = "hsl(" ++ hStr ++ ", 92%, 56%)"
            , bright = "hsl(" ++ hStr ++ ", 100%, 76%)"
            , soft = "hsla(" ++ hStr ++ ", 92%, 56%, 0.28)"
            }


ff : Float -> String
ff v =
    String.fromFloat (toFloat (round (v * 100)) / 100)


viewCanvas : Model -> Html msg
viewCanvas model =
    let
        pf =
            model.playfield

        w =
            max 1 pf.width

        h =
            max 1 pf.height

        deployAlpha =
            easeOutCubic model.deploy

        palette =
            lightPalette model.lightRing.mode model.nowMs

        inTunnel =
            case model.ballState of
                InTunnel _ ->
                    True

                _ ->
                    False
    in
    svg
        [ SA.class "pb-canvas"
        , Html.Attributes.attribute "aria-hidden" "true"
        , SA.width (ff w)
        , SA.height (ff h)
        , SA.viewBox ("0 0 " ++ ff w ++ " " ++ ff h)
        , SA.preserveAspectRatio "none"
        , SA.overflow "hidden"
        ]
        [ viewDefs
        , viewCabinetAndRails model.isDesktop pf model.rails model.mascotGuards deployAlpha
        , if deployAlpha > 0.05 then
            viewCabinetRimLights model.isDesktop pf model.lightRing palette model.nowMs deployAlpha

          else
            g [] []
        , viewPlungerLane model deployAlpha
        , if deployAlpha > 0.05 then
            viewWordTargets model.targets model.mascotBumper palette deployAlpha

          else
            g [] []
        , if deployAlpha > 0.05 then
            viewLightRing model.lightRing palette model.nowMs deployAlpha

          else
            g [] []
        , if deployAlpha > 0.05 then
            viewRollovers model.rollovers model.nowMs deployAlpha

          else
            g [] []
        , if deployAlpha > 0.05 then
            viewSpinner model.spinner palette deployAlpha

          else
            g [] []
        , if deployAlpha > 0.05 then
            viewTunnels model.tunnels model.ballState deployAlpha

          else
            g [] []
        , if deployAlpha > 0.05 then
            viewPopBumpers model.popBumpers palette deployAlpha

          else
            g [] []
        , viewArmsAndFlippers model.isDesktop model.flippers deployAlpha
        , viewParticles model.particles
        , if inTunnel then
            g [] []

          else
            case model.ball of
                Just ball ->
                    viewBall ball

                Nothing ->
                    g [] []
        , viewFloaters model.floaters
        ]


viewDefs : Svg msg
viewDefs =
    defs []
        [ radialGradient
            [ SA.id "pb-ball-grad"
            , SA.cx "32%"
            , SA.cy "32%"
            , SA.r "68%"
            ]
            [ stop [ SA.offset "0%", SA.stopColor "#fffdf5" ] []
            , stop [ SA.offset "35%", SA.stopColor colGoldBright ] []
            , stop [ SA.offset "85%", SA.stopColor colGold ] []
            , stop [ SA.offset "100%", SA.stopColor colAccent ] []
            ]
        , radialGradient
            [ SA.id "pb-tunnel-grad"
            , SA.cx "50%"
            , SA.cy "50%"
            , SA.r "50%"
            ]
            [ stop [ SA.offset "0%", SA.stopColor "#120c05" ] []
            , stop [ SA.offset "65%", SA.stopColor "#2a1b0b" ] []
            , stop [ SA.offset "100%", SA.stopColor colAccent ] []
            ]
        ]


viewCabinetAndRails : Bool -> Playfield -> List Rail -> List Rail -> Float -> Svg msg
viewCabinetAndRails isDesktop pf rails mascotGuards deployAlpha =
    if deployAlpha <= 0.02 then
        g [] []

    else
        let
            corner =
                if isDesktop then
                    62

                else
                    42

            framePts =
                [ ( pf.tableLeft, pf.tableBottom )
                , ( pf.tableLeft, pf.tableTop + corner )
                , ( pf.tableLeft + corner, pf.tableTop )
                , ( pf.tableRight - corner, pf.tableTop )
                , ( pf.tableRight, pf.tableTop + corner )
                , ( pf.tableRight, pf.tableBottom )
                ]
                    |> List.map (\( x, y ) -> ff x ++ "," ++ ff y)
                    |> String.join " "

            renderRail r =
                [ line
                    [ SA.x1 (ff r.ax)
                    , SA.y1 (ff r.ay)
                    , SA.x2 (ff r.bx)
                    , SA.y2 (ff r.by)
                    , SA.stroke colBorderStrong
                    , SA.strokeWidth "4"
                    , SA.strokeLinecap "round"
                    , SA.opacity (ff (deployAlpha * 0.85))
                    ]
                    []
                , line
                    [ SA.x1 (ff r.ax)
                    , SA.y1 (ff r.ay)
                    , SA.x2 (ff r.bx)
                    , SA.y2 (ff r.by)
                    , SA.stroke colGold
                    , SA.strokeWidth "1.3"
                    , SA.strokeLinecap "round"
                    , SA.opacity (ff (deployAlpha * 0.85))
                    ]
                    []
                ]

            renderGuard r =
                renderRail r
                    ++ [ circle
                            [ SA.cx (ff r.ax)
                            , SA.cy (ff r.ay)
                            , SA.r "3.2"
                            , SA.fill colGoldBright
                            , SA.stroke colInk
                            , SA.strokeWidth "1"
                            , SA.opacity (ff (deployAlpha * 0.9))
                            ]
                            []
                       , circle
                            [ SA.cx (ff r.bx)
                            , SA.cy (ff r.by)
                            , SA.r "3.2"
                            , SA.fill colGoldBright
                            , SA.stroke colInk
                            , SA.strokeWidth "1"
                            , SA.opacity (ff (deployAlpha * 0.9))
                            ]
                            []
                       ]

            railNodes =
                List.concatMap renderRail rails

            guardNodes =
                List.concatMap renderGuard mascotGuards
        in
        g []
            (polyline
                [ SA.points framePts
                , SA.fill "none"
                , SA.stroke colBorderStrong
                , SA.strokeWidth "2.5"
                , SA.opacity (ff (deployAlpha * 0.85))
                ]
                []
                :: polyline
                    [ SA.points framePts
                    , SA.fill "none"
                    , SA.stroke colGold
                    , SA.strokeWidth "1"
                    , SA.opacity (ff (deployAlpha * 0.55))
                    ]
                    []
                :: (railNodes ++ guardNodes)
            )


viewCabinetRimLights : Bool -> Playfield -> LightRing -> LightPalette -> Float -> Float -> Svg msg
viewCabinetRimLights isDesktop pf lr palette nowMs deployAlpha =
    let
        corner =
            if isDesktop then
                62

            else
                42

        sideCount =
            if isDesktop then
                7

            else
                5

        topCount =
            if isDesktop then
                6

            else
                4

        sideTopY =
            pf.tableTop + corner + 18

        sideBotY =
            pf.tableBottom - 76

        leftPts =
            List.range 0 (sideCount - 1)
                |> List.map
                    (\i ->
                        let
                            t =
                                toFloat i / toFloat (max 1 (sideCount - 1))
                        in
                        ( pf.tableLeft + 4, sideBotY - (sideBotY - sideTopY) * t )
                    )

        topLeftX =
            pf.tableLeft + corner + 14

        topRightX =
            pf.tableRight - corner - 14

        topPts =
            List.range 0 (topCount - 1)
                |> List.map
                    (\i ->
                        let
                            t =
                                toFloat i / toFloat (max 1 (topCount - 1))
                        in
                        ( topLeftX + (topRightX - topLeftX) * t, pf.tableTop + 4 )
                    )

        rightPts =
            List.range 0 (sideCount - 1)
                |> List.map
                    (\i ->
                        let
                            t =
                                toFloat i / toFloat (max 1 (sideCount - 1))
                        in
                        ( pf.tableRight - 4, sideTopY + (sideBotY - sideTopY) * t )
                    )

        allPts =
            leftPts ++ topPts ++ rightPts

        isShow =
            lr.showTimer > 0

        isWave =
            lr.waveTimer > 0

        speed =
            if isShow then
                0.014

            else if isWave then
                0.009

            else
                0.0042

        phase =
            nowMs * speed

        renderLed idx ( lx, ly ) =
            let
                wave =
                    0.5 + 0.5 * sin (phase - toFloat idx * 0.62)

                litStrength =
                    if isShow then
                        0.45 + wave * 0.55

                    else if isWave then
                        0.32 + wave * 0.68

                    else
                        0.18 + wave * 0.62

                ledCol =
                    if isShow then
                        let
                            hue =
                                modBy 360 (round (nowMs * 0.25) + idx * 24)
                        in
                        "hsl(" ++ String.fromInt hue ++ ", 96%, 68%)"

                    else if wave > 0.68 then
                        palette.bright

                    else
                        palette.primary
                isLitLed =
                    isShow || wave > 0.45
            in
            g [ SA.opacity (ff deployAlpha) ]
                [ circle
                    [ SA.cx (ff lx)
                    , SA.cy (ff ly)
                    , SA.r "3.8"
                    , SA.fill colHousing
                    , SA.stroke colOutlineDark
                    , SA.strokeWidth "0.9"
                    ]
                    []
                , circle
                    [ SA.cx (ff lx)
                    , SA.cy (ff ly)
                    , SA.r "2.4"
                    , SA.fill
                        (if isLitLed then
                            ledCol

                         else
                            colSocket
                        )
                    , SA.stroke
                        (if isLitLed then
                            colOutlineDark

                         else
                            colHardwareRim
                        )
                    , SA.strokeWidth "0.6"
                    ]
                    []
                , if isLitLed && (wave > 0.7 || isShow) then
                    circle
                        [ SA.cx (ff (lx - 0.6))
                        , SA.cy (ff (ly - 0.6))
                        , SA.r "0.8"
                        , SA.fill colSpecular
                        ]
                        []

                  else
                    g [] []
                ]
    in
    g [] (List.indexedMap renderLed allPts)


viewLightRing : LightRing -> LightPalette -> Float -> Float -> Svg msg
viewLightRing lr palette nowMs deployAlpha =
    let
        isShow =
            lr.showTimer > 0

        innerR =
            lr.r * 0.58

        outerR =
            lr.r * 0.94

        wedgeHalfAng =
            pi / 11

        strobeIdx =
            modBy 8 (floor (nowMs / 75))

        rankLabel =
            if lr.rank >= 4 then
                "HYPER"

            else
                "SYS " ++ String.fromInt (max 1 lr.rank)

        renderLamp i =
            let
                ang =
                    -pi / 2 + toFloat i * (pi / 4)

                a0 =
                    ang - wedgeHalfAng

                a1 =
                    ang + wedgeHalfAng

                p1x =
                    lr.x + cos a0 * innerR

                p1y =
                    lr.y + sin a0 * innerR

                p2x =
                    lr.x + cos a0 * outerR

                p2y =
                    lr.y + sin a0 * outerR

                p3x =
                    lr.x + cos ang * (outerR + 3.5)

                p3y =
                    lr.y + sin ang * (outerR + 3.5)

                p4x =
                    lr.x + cos a1 * outerR

                p4y =
                    lr.y + sin a1 * outerR

                p5x =
                    lr.x + cos a1 * innerR

                p5y =
                    lr.y + sin a1 * innerR

                pts =
                    [ ( p1x, p1y ), ( p2x, p2y ), ( p3x, p3y ), ( p4x, p4y ), ( p5x, p5y ) ]
                        |> List.map (\( px, py ) -> ff px ++ "," ++ ff py)
                        |> String.join " "

                isLit =
                    if isShow then
                        modBy 2 (i + strobeIdx) == 0 || i == strobeIdx

                    else
                        i < lr.litCount

                lampCol =
                    if isShow then
                        let
                            hue =
                                modBy 360 (round (nowMs * 0.3) + i * 45)
                        in
                        "hsl(" ++ String.fromInt hue ++ ", 96%, 66%)"

                    else if isLit then
                        palette.bright

                    else
                        colSocket

                specX =
                    lr.x + cos ang * ((innerR + outerR) * 0.5)

                specY =
                    lr.y + sin ang * ((innerR + outerR) * 0.5)
            in
            g []
                [ polygon
                    [ SA.points pts
                    , SA.fill lampCol
                    , SA.stroke
                        (if isLit then
                            colOutlineDark

                         else
                            colHardwareRim
                        )
                    , SA.strokeWidth "1.2"
                    , SA.strokeLinejoin "round"
                    ]
                    []
                , if isLit then
                    circle
                        [ SA.cx (ff specX)
                        , SA.cy (ff specY)
                        , SA.r "1.7"
                        , SA.fill colSpecular
                        ]
                        []

                  else
                    g [] []
                ]

        waveNodes =
            if lr.waveTimer > 0.02 then
                [ circle
                    [ SA.cx (ff lr.x)
                    , SA.cy (ff lr.y)
                    , SA.r (ff (lr.r + 5 + (1 - lr.waveTimer) * 22))
                    , SA.fill "none"
                    , SA.stroke palette.bright
                    , SA.strokeWidth "2.6"
                    , SA.opacity (ff (lr.waveTimer * 0.9))
                    ]
                    []
                ]

            else
                []
    in
    g [ SA.opacity (ff deployAlpha) ]
        ([ -- Outer dark casing for razor-sharp separation from text behind it
           circle
            [ SA.cx (ff lr.x)
            , SA.cy (ff lr.y)
            , SA.r (ff (lr.r + 6.5))
            , SA.fill colHousing
            , SA.stroke colOutlineDark
            , SA.strokeWidth "1.8"
            ]
            []
         , -- Solid enamel outer bezel ring
           circle
            [ SA.cx (ff lr.x)
            , SA.cy (ff lr.y)
            , SA.r (ff (lr.r + 4))
            , SA.fill colHousing
            , SA.stroke
                (if isShow then
                    palette.bright

                 else
                    palette.primary
                )
            , SA.strokeWidth "2.2"
            ]
            []
         , -- Solid inner emblem housing
           circle
            [ SA.cx (ff lr.x)
            , SA.cy (ff lr.y)
            , SA.r (ff (innerR - 2.5))
            , SA.fill colOutlineDark
            , SA.stroke
                (if isShow then
                    palette.bright

                 else
                    palette.primary
                )
            , SA.strokeWidth "1.8"
            ]
            []
         ]
            ++ List.map renderLamp (List.range 0 7)
            ++ waveNodes
            ++ [ text_
                    [ SA.x (ff lr.x)
                    , SA.y (ff (lr.y + 3))
                    , SA.fill
                        (if isShow then
                            colSpecular

                         else
                            palette.bright
                        )
                    , SA.fontFamily "ui-monospace, SFMono-Regular, \"JetBrains Mono\", Menlo, monospace"
                    , SA.fontSize "8.5"
                    , SA.fontWeight "700"
                    , SA.textAnchor "middle"
                    ]
                    [ Svg.text rankLabel ]
               ]
        )


viewRollovers : List Rollover -> Float -> Float -> Svg msg
viewRollovers rollovers nowMs deployAlpha =
    let
        renderRollover rv =
            let
                pal =
                    lightPalette rv.mode nowMs

                starR =
                    rv.r * 0.72

                innerR =
                    starR * 0.42

                starPts =
                    [ ( rv.x, rv.y - starR )
                    , ( rv.x + innerR, rv.y - innerR )
                    , ( rv.x + starR, rv.y )
                    , ( rv.x + innerR, rv.y + innerR )
                    , ( rv.x, rv.y + starR )
                    , ( rv.x - innerR, rv.y + innerR )
                    , ( rv.x - starR, rv.y )
                    , ( rv.x - innerR, rv.y - innerR )
                    ]
                        |> List.map (\( px, py ) -> ff px ++ "," ++ ff py)
                        |> String.join " "
            in
            g []
                [ if rv.pulse > 0.02 then
                    circle
                        [ SA.cx (ff rv.x)
                        , SA.cy (ff rv.y)
                        , SA.r (ff (rv.r + 3 + (1 - rv.pulse) * 14))
                        , SA.fill "none"
                        , SA.stroke pal.bright
                        , SA.strokeWidth "2.4"
                        , SA.opacity (ff (rv.pulse * 0.92))
                        ]
                        []

                  else
                    g [] []
                , -- Solid opaque dark bezel socket
                  circle
                    [ SA.cx (ff rv.x)
                    , SA.cy (ff rv.y)
                    , SA.r (ff (rv.r * 0.96))
                    , SA.fill colHousing
                    , SA.stroke colOutlineDark
                    , SA.strokeWidth "1.5"
                    ]
                    []
                , circle
                    [ SA.cx (ff rv.x)
                    , SA.cy (ff rv.y)
                    , SA.r (ff (rv.r * 0.84))
                    , SA.fill
                        (if rv.lit then
                            pal.primary

                         else
                            colSocket
                        )
                    , SA.stroke
                        (if rv.lit then
                            pal.bright

                         else
                            pal.primary
                        )
                    , SA.strokeWidth "1.8"
                    ]
                    []
                , polygon
                    [ SA.points starPts
                    , SA.fill
                        (if rv.lit then
                            colSpecular

                         else
                            colHousing
                        )
                    , SA.stroke
                        (if rv.lit then
                            colOutlineDark

                         else
                            pal.primary
                        )
                    , SA.strokeWidth "1.1"
                    ]
                    []
                , -- Solid high-contrast badge behind label
                  rect
                    [ SA.x (ff (rv.x - 6.5))
                    , SA.y (ff (rv.y + rv.r + 1.5))
                    , SA.width "13"
                    , SA.height "11"
                    , SA.rx "2.5"
                    , SA.fill colHousing
                    , SA.stroke
                        (if rv.lit then
                            pal.bright

                         else
                            colHardwareRim
                        )
                    , SA.strokeWidth "1"
                    ]
                    []
                , text_
                    [ SA.x (ff rv.x)
                    , SA.y (ff (rv.y + rv.r + 9.5))
                    , SA.fill
                        (if rv.lit then
                            colSpecular

                         else
                            pal.bright
                        )
                    , SA.fontFamily "ui-monospace, SFMono-Regular, \"JetBrains Mono\", Menlo, monospace"
                    , SA.fontSize "8"
                    , SA.fontWeight "700"
                    , SA.textAnchor "middle"
                    ]
                    [ Svg.text rv.label ]
                ]
    in
    g [ SA.opacity (ff deployAlpha) ] (List.map renderRollover rollovers)


viewSpinner : Spinner -> LightPalette -> Float -> Svg msg
viewSpinner sp palette deployAlpha =
    let
        leftX =
            sp.x - sp.halfW

        rightX =
            sp.x + sp.halfW

        bladeHalfH =
            max 1.4 (7.5 * abs (cos sp.angle))

        spinning =
            abs sp.spinVel > 1.0 || sp.pulse > 0.02

        motionAlpha =
            clampFloat 0 1 (max sp.pulse (abs sp.spinVel / 28))
    in
    g [ SA.opacity (ff deployAlpha) ]
        [ -- Solid dark backing housing for crisp contrast over background
          rect
            [ SA.x (ff (leftX - 3))
            , SA.y (ff (sp.y - 12))
            , SA.width (ff (max 6 (sp.halfW * 2 + 6)))
            , SA.height "23"
            , SA.rx "4"
            , SA.fill colHousing
            , SA.stroke
                (if spinning then
                    palette.bright

                 else
                    colOutlineDark
                )
            , SA.strokeWidth "1.5"
            ]
            []
        , -- Glowing header bar
          line
            [ SA.x1 (ff leftX)
            , SA.y1 (ff (sp.y - 9.5))
            , SA.x2 (ff rightX)
            , SA.y2 (ff (sp.y - 9.5))
            , SA.stroke
                (if spinning then
                    colSpecular

                 else
                    palette.bright
                )
            , SA.strokeWidth "2.4"
            , SA.strokeLinecap "round"
            ]
            []
        , -- Support posts
          line
            [ SA.x1 (ff leftX)
            , SA.y1 (ff (sp.y - 9.5))
            , SA.x2 (ff leftX)
            , SA.y2 (ff (sp.y + 8))
            , SA.stroke colBorderStrong
            , SA.strokeWidth "3"
            , SA.strokeLinecap "round"
            ]
            []
        , line
            [ SA.x1 (ff rightX)
            , SA.y1 (ff (sp.y - 9.5))
            , SA.x2 (ff rightX)
            , SA.y2 (ff (sp.y + 8))
            , SA.stroke colBorderStrong
            , SA.strokeWidth "3"
            , SA.strokeLinecap "round"
            ]
            []
        , -- 100% opaque 3D-foreshortened spinning blade
          rect
            [ SA.x (ff (leftX + 3))
            , SA.y (ff (sp.y - bladeHalfH))
            , SA.width (ff (max 4 (sp.halfW * 2 - 6)))
            , SA.height (ff (bladeHalfH * 2))
            , SA.rx "1.5"
            , SA.fill
                (if spinning then
                    palette.bright

                 else
                    palette.primary
                )
            , SA.stroke colOutlineDark
            , SA.strokeWidth "1.2"
            ]
            []
        , -- Specular highlight stripe on blade
          if bladeHalfH > 2.2 then
            line
                [ SA.x1 (ff (leftX + 6))
                , SA.y1 (ff sp.y)
                , SA.x2 (ff (rightX - 6))
                , SA.y2 (ff sp.y)
                , SA.stroke colSpecular
                , SA.strokeWidth "1.2"
                , SA.strokeLinecap "round"
                ]
                []

          else
            g [] []
        , -- Post rivets
          circle [ SA.cx (ff leftX), SA.cy (ff sp.y), SA.r "2.6", SA.fill palette.bright, SA.stroke colOutlineDark, SA.strokeWidth "1" ] []
        , circle [ SA.cx (ff rightX), SA.cy (ff sp.y), SA.r "2.6", SA.fill palette.bright, SA.stroke colOutlineDark, SA.strokeWidth "1" ] []
        ]


viewPlungerLane : Model -> Float -> Svg msg
viewPlungerLane model deployAlpha =
    if deployAlpha <= 0.05 then
        g [] []

    else
        let
            pf =
                model.playfield

            divX =
                plungerDividerX pf

            laneCx =
                plungerLaneCenterX pf

            corner =
                if model.isDesktop then
                    62

                else
                    42

            gateBottomY =
                pf.tableTop + corner + 22

            gateTopY =
                pf.tableTop + 14

            charge =
                if model.ballState == OnPlunger then
                    clampFloat 0 1 model.plungerCharge

                else
                    0

            headY =
                plungerBallY pf charge + 9

            springTop =
                headY + 4

            pBottom =
                plungerBottomY pf

            springBottom =
                pBottom - 6

            coils =
                7

            springPts =
                List.range 0 (coils * 2)
                    |> List.map
                        (\i ->
                            let
                                t =
                                    toFloat i / toFloat (coils * 2)

                                py =
                                    springTop + (springBottom - springTop) * t

                                px =
                                    if i == 0 || i == coils * 2 then
                                        laneCx

                                    else if modBy 2 i == 1 then
                                        laneCx - 7

                                    else
                                        laneCx + 7
                            in
                            ff px ++ "," ++ ff py
                        )
                    |> String.join " "

            -- Charge bar along the right inner edge of the plunger lane
            barMaxH =
                56

            barH =
                barMaxH * charge

            barX =
                pf.tableRight - 5

            barBottomY =
                pBottom - 10

            readyChevron =
                if model.mode == Playing && model.ballState == OnPlunger && charge < 0.05 then
                    [ polyline
                        [ SA.points
                            (ff (laneCx - 5)
                                ++ ","
                                ++ ff (headY - 26)
                                ++ " "
                                ++ ff laneCx
                                ++ ","
                                ++ ff (headY - 32)
                                ++ " "
                                ++ ff (laneCx + 5)
                                ++ ","
                                ++ ff (headY - 26)
                            )
                        , SA.fill "none"
                        , SA.stroke colGoldBright
                        , SA.strokeWidth "1.8"
                        , SA.strokeLinecap "round"
                        , SA.strokeLinejoin "round"
                        , SA.opacity (ff (deployAlpha * 0.85))
                        ]
                        []
                    ]

                else
                    []
        in
        g [ SA.opacity (ff deployAlpha) ]
            ([ -- Subtle plunger lane track shading
               rect
                [ SA.x (ff divX)
                , SA.y (ff gateBottomY)
                , SA.width (ff plungerLaneWidth)
                , SA.height (ff (max 1 (pBottom - gateBottomY)))
                , SA.fill colGold
                , SA.fillOpacity "0.05"
                ]
                []
             , -- One-way exit gate wire at top of divider wall
               line
                [ SA.x1 (ff divX)
                , SA.y1 (ff gateBottomY)
                , SA.x2 (ff (divX - 4))
                , SA.y2 (ff gateTopY)
                , SA.stroke colGoldBright
                , SA.strokeWidth "1.5"
                , SA.strokeDasharray "3 3"
                , SA.opacity "0.7"
                ]
                []
             , -- Plunger base plate
               line
                [ SA.x1 (ff (divX + 3))
                , SA.y1 (ff springBottom)
                , SA.x2 (ff (pf.tableRight - 3))
                , SA.y2 (ff springBottom)
                , SA.stroke colBorderStrong
                , SA.strokeWidth "3"
                , SA.strokeLinecap "round"
                ]
                []
             , -- Coiled plunger spring
               polyline
                [ SA.points springPts
                , SA.fill "none"
                , SA.stroke
                    (if charge > 0.65 then
                        colGoldBright

                     else
                        colGold
                    )
                , SA.strokeWidth "1.8"
                , SA.strokeLinecap "round"
                , SA.strokeLinejoin "round"
                ]
                []
             , -- Plunger striker head
               rect
                [ SA.x (ff (laneCx - 9))
                , SA.y (ff headY)
                , SA.width "18"
                , SA.height "5"
                , SA.rx "2"
                , SA.fill colGold
                , SA.stroke colInk
                , SA.strokeWidth "1"
                ]
                []
             , -- Charge meter track
               rect
                [ SA.x (ff barX)
                , SA.y (ff (barBottomY - barMaxH))
                , SA.width "3"
                , SA.height (ff barMaxH)
                , SA.rx "1.5"
                , SA.fill colBorderStrong
                , SA.fillOpacity "0.28"
                ]
                []
             , -- Charge meter fill
               if barH > 0.5 then
                rect
                    [ SA.x (ff barX)
                    , SA.y (ff (barBottomY - barH))
                    , SA.width "3"
                    , SA.height (ff barH)
                    , SA.rx "1.5"
                    , SA.fill colGoldBright
                    ]
                    []

               else
                g [] []
             ]
                ++ readyChevron
            )


viewTunnels : List Tunnel -> BallState -> Float -> Svg msg
viewTunnels tunnels ballState deployAlpha =
    let
        travelPulse =
            case ballState of
                InTunnel info ->
                    0.5 + 0.5 * sin (info.timer * 24)

                _ ->
                    0

        conduitNode =
            case tunnels of
                t1 :: t2 :: _ ->
                    let
                        midX =
                            (t1.x + t2.x) / 2

                        midY =
                            max t1.y t2.y + 28

                        maxPulse =
                            max travelPulse (max t1.pulse t2.pulse)

                        dStr =
                            "M "
                                ++ ff t1.x
                                ++ " "
                                ++ ff t1.y
                                ++ " Q "
                                ++ ff midX
                                ++ " "
                                ++ ff midY
                                ++ " "
                                ++ ff t2.x
                                ++ " "
                                ++ ff t2.y
                    in
                    [ path
                        [ SA.d dStr
                        , SA.fill "none"
                        , SA.stroke
                            (if maxPulse > 0.1 then
                                colGoldBright

                             else
                                colBorderStrong
                            )
                        , SA.strokeWidth
                            (if maxPulse > 0.1 then
                                "2.4"

                             else
                                "1.2"
                            )
                        , SA.strokeDasharray "6 5"
                        , SA.strokeDashoffset (ff (travelPulse * 22))
                        , SA.opacity (ff (deployAlpha * (0.2 + maxPulse * 0.72)))
                        ]
                        []
                    ]

                _ ->
                    []

        tunnelNodes =
            List.map
                (\tn ->
                    let
                        glow =
                            max tn.pulse travelPulse
                    in
                    g [ SA.opacity (ff deployAlpha) ]
                        [ -- Outer glow ring when active
                          if glow > 0.02 then
                            circle
                                [ SA.cx (ff tn.x)
                                , SA.cy (ff tn.y)
                                , SA.r (ff (tn.r + 4 + (1 - glow) * 10))
                                , SA.fill "none"
                                , SA.stroke colGoldBright
                                , SA.strokeWidth "2"
                                , SA.opacity (ff (glow * 0.8))
                                ]
                                []

                          else
                            g [] []
                        , -- Dark tunnel mouth
                          circle
                            [ SA.cx (ff tn.x)
                            , SA.cy (ff tn.y)
                            , SA.r (ff tn.r)
                            , SA.fill "url(#pb-tunnel-grad)"
                            , SA.stroke
                                (if glow > 0.1 then
                                    colGoldBright

                                 else
                                    colGold
                                )
                            , SA.strokeWidth "2"
                            ]
                            []
                        , -- Inner vortex ring
                          circle
                            [ SA.cx (ff tn.x)
                            , SA.cy (ff tn.y)
                            , SA.r (ff (tn.r * 0.56))
                            , SA.fill "none"
                            , SA.stroke colGoldBright
                            , SA.strokeWidth "1"
                            , SA.strokeDasharray "3 3"
                            , SA.opacity (ff (0.45 + glow * 0.55))
                            ]
                            []
                        , -- Label below tunnel
                          text_
                            [ SA.x (ff tn.x)
                            , SA.y (ff (tn.y + tn.r + 10))
                            , SA.fill colInkSubtle
                            , SA.fontFamily "ui-monospace, SFMono-Regular, \"JetBrains Mono\", Menlo, monospace"
                            , SA.fontSize "8"
                            , SA.fontWeight "700"
                            , SA.textAnchor "middle"
                            ]
                            [ Svg.text tn.label ]
                        ]
                )
                tunnels
    in
    g [] (conduitNode ++ tunnelNodes)


viewPopBumpers : List PopBumper -> LightPalette -> Float -> Svg msg
viewPopBumpers bumpers palette deployAlpha =
    g [ SA.opacity (ff deployAlpha) ]
        (List.map
            (\pb ->
                let
                    scaleBoost =
                        pb.hitFlash * 2.5
                in
                g []
                    [ if pb.hitFlash > 0.02 then
                        circle
                            [ SA.cx (ff pb.x)
                            , SA.cy (ff pb.y)
                            , SA.r (ff (pb.r + 4 + (1 - pb.hitFlash) * 14))
                            , SA.fill "none"
                            , SA.stroke palette.bright
                            , SA.strokeWidth "2.5"
                            , SA.opacity (ff (pb.hitFlash * 0.85))
                            ]
                            []

                      else
                        g [] []
                    , circle
                        [ SA.cx (ff pb.x)
                        , SA.cy (ff pb.y)
                        , SA.r (ff (pb.r + scaleBoost + 1.5))
                        , SA.fill colHousing
                        , SA.stroke colOutlineDark
                        , SA.strokeWidth "1.4"
                        ]
                        []
                    , circle
                        [ SA.cx (ff pb.x)
                        , SA.cy (ff pb.y)
                        , SA.r (ff (pb.r + scaleBoost))
                        , SA.fill
                            (if pb.hitFlash > 0.2 then
                                colSpecular

                             else
                                colSocket
                            )
                        , SA.stroke
                            (if pb.hitFlash > 0.2 then
                                palette.bright

                             else
                                palette.primary
                            )
                        , SA.strokeWidth "2.6"
                        ]
                        []
                    , circle
                        [ SA.cx (ff pb.x)
                        , SA.cy (ff pb.y)
                        , SA.r (ff ((pb.r + scaleBoost) * 0.68))
                        , SA.fill
                            (if pb.hitFlash > 0.2 then
                                palette.bright

                             else
                                palette.primary
                            )
                        , SA.stroke colOutlineDark
                        , SA.strokeWidth "1.3"
                        ]
                        []
                    , text_
                        [ SA.x (ff pb.x)
                        , SA.y (ff (pb.y + 3))
                        , SA.fill colOutlineDark
                        , SA.fontFamily "ui-monospace, SFMono-Regular, \"JetBrains Mono\", Menlo, monospace"
                        , SA.fontSize "9"
                        , SA.fontWeight "700"
                        , SA.textAnchor "middle"
                        ]
                        [ Svg.text "25" ]
                    ]
            )
            bumpers
        )


viewWordTargets : List Target -> Maybe MascotBumper -> LightPalette -> Float -> Svg msg
viewWordTargets targets maybeMascot palette deployAlpha =
    let
        renderTarget tg =
            let
                recoil =
                    tg.kick * 2.4

                rx =
                    tg.x - 2 - recoil

                ry =
                    tg.y - 1.5 - recoil * 0.6

                rw =
                    tg.w + 4 + recoil * 2

                rh =
                    tg.h + 3 + recoil * 1.2

                padNode =
                    if tg.lit then
                        [ rect
                            [ SA.x (ff rx)
                            , SA.y (ff ry)
                            , SA.width (ff rw)
                            , SA.height (ff rh)
                            , SA.rx "3"
                            , SA.fill "none"
                            , SA.stroke
                                (if tg.hitFlash > 0.1 then
                                    palette.bright

                                 else
                                    palette.primary
                                )
                            , SA.strokeWidth
                                (if tg.hitFlash > 0.1 then
                                    "2.2"

                                 else
                                    "1.6"
                                )
                            ]
                            []
                        , circle
                            [ SA.cx (ff (rx + rw - 3))
                            , SA.cy (ff (ry + 3))
                            , SA.r "2.4"
                            , SA.fill palette.bright
                            , SA.stroke colOutlineDark
                            , SA.strokeWidth "1"
                            ]
                            []
                        ]

                    else
                        []

                hitBurstNode =
                    if tg.hitFlash > 0.04 || tg.kick > 0.04 then
                        let
                            strength =
                                max tg.hitFlash tg.kick

                            pad =
                                (1 - strength) * 7
                        in
                        [ rect
                            [ SA.x (ff (rx - pad))
                            , SA.y (ff (ry - pad * 0.6))
                            , SA.width (ff (rw + pad * 2))
                            , SA.height (ff (rh + pad * 1.2))
                            , SA.rx "4"
                            , SA.fill "none"
                            , SA.stroke palette.bright
                            , SA.strokeOpacity (ff (strength * 0.85))
                            , SA.strokeWidth "1.6"
                            ]
                            []
                        ]

                    else
                        []
            in
            padNode ++ hitBurstNode

        targetNodes =
            List.concatMap renderTarget targets

        mascotNode =
            case maybeMascot of
                Just mb ->
                    let
                        halo =
                            [ circle
                                [ SA.cx (ff mb.x)
                                , SA.cy (ff mb.y)
                                , SA.r (ff (mb.r + 5))
                                , SA.fill "none"
                                , SA.stroke palette.primary
                                , SA.strokeWidth "1.6"
                                , SA.strokeDasharray "4 3"
                                , SA.opacity "0.78"
                                ]
                                []
                            , text_
                                [ SA.x (ff mb.x)
                                , SA.y (ff (mb.y - mb.r - 8))
                                , SA.fill palette.bright
                                , SA.fontFamily "ui-monospace, SFMono-Regular, \"JetBrains Mono\", Menlo, monospace"
                                , SA.fontSize "8.5"
                                , SA.fontWeight "700"
                                , SA.textAnchor "middle"
                                ]
                                [ Svg.text "500" ]
                            ]

                        flashRing =
                            if mb.hitFlash > 0 then
                                [ circle
                                    [ SA.cx (ff mb.x)
                                    , SA.cy (ff mb.y)
                                    , SA.r (ff (mb.r + (1 - mb.hitFlash) * 22))
                                    , SA.fill "none"
                                    , SA.stroke palette.bright
                                    , SA.strokeWidth "3.5"
                                    , SA.opacity (ff (mb.hitFlash * 0.88))
                                    ]
                                    []
                                ]

                            else
                                []
                    in
                    halo ++ flashRing

                Nothing ->
                    []
    in
    g [ SA.opacity (ff deployAlpha) ] (targetNodes ++ mascotNode)


viewArmsAndFlippers : Bool -> List Flipper -> Float -> Svg msg
viewArmsAndFlippers isDesktop flippers deployAlpha =
    g []
        (List.map
            (\fl ->
                g
                    [ SA.class
                        (if fl.side == LeftSide then
                            "pb-paddle pb-paddle--left"

                         else
                            "pb-paddle pb-paddle--right"
                        )
                    ]
                    [ viewMechanicalArm isDesktop fl deployAlpha 1
                    , viewFlipper fl (0.9 + deployAlpha * 0.1)
                    ]
            )
            flippers
        )


viewMechanicalArm : Bool -> Flipper -> Float -> Float -> Svg msg
viewMechanicalArm isDesktop fl deployAlpha outerAlpha =
    let
        isLeft =
            fl.side == LeftSide

        dir =
            if isLeft then
                1

            else
                -1

        bx =
            fl.baseX + dir * (if isDesktop then 10 else 12)

        by =
            fl.baseY

        wx =
            fl.x

        wy =
            fl.y

        reach =
            sqrt ((fl.deployedX - bx) ^ 2 + (fl.deployedY - by) ^ 2)

        l1 =
            if isDesktop then
                max 70 (reach * 0.56)

            else
                29 + (max 52 (reach * 0.54) - 29) * deployAlpha

        l2 =
            if isDesktop then
                max 66 (reach * 0.54)

            else
                27 + (max 50 (reach * 0.52) - 27) * deployAlpha

        elbow =
            solveElbow bx by wx wy l1 l2 dir

        plateW =
            if isDesktop then
                16

            else
                20

        plateH =
            if isDesktop then
                44

            else
                54

        plateX =
            if isLeft then
                0

            else
                fl.baseX - plateW

        alpha =
            outerAlpha * (0.9 + deployAlpha * 0.1)

        upperOuter =
            if isDesktop then
                "11"

            else
                "13.5"

        upperMid =
            if isDesktop then
                "6.5"

            else
                "8"

        upperGold =
            if isDesktop then
                "1.6"

            else
                "2.4"

        foreOuter =
            if isDesktop then
                "9"

            else
                "11.5"

        foreMid =
            if isDesktop then
                "4.5"

            else
                "6"

        foreGold =
            if isDesktop then
                "1.4"

            else
                "2"

        shoulderR =
            if isDesktop then
                "6.5"

            else
                "8"

        elbowR =
            if isDesktop then
                "6"

            else
                "7.2"

        pinR =
            if isDesktop then
                "2.4"

            else
                "3.2"
    in
    g [ SA.opacity (ff alpha), SA.strokeLinecap "round", SA.strokeLinejoin "round" ]
        [ -- 1. Wall-mounted servo bracket
          rect
            [ SA.x (ff plateX)
            , SA.y (ff (by - plateH / 2))
            , SA.width (ff plateW)
            , SA.height (ff plateH)
            , SA.fill colPaneHeader
            , SA.stroke colBorderStrong
            , SA.strokeWidth "1.5"
            ]
            []
        , circle [ SA.cx (ff (plateX + plateW / 2)), SA.cy (ff (by - 16)), SA.r "2.2", SA.fill colInkSubtle ] []
        , circle [ SA.cx (ff (plateX + plateW / 2)), SA.cy (ff (by + 16)), SA.r "2.2", SA.fill colInkSubtle ] []

        -- 2. Upper arm beam (base -> elbow)
        , line [ SA.x1 (ff bx), SA.y1 (ff by), SA.x2 (ff elbow.x), SA.y2 (ff elbow.y), SA.stroke colInkMuted, SA.strokeWidth upperOuter ] []
        , line [ SA.x1 (ff bx), SA.y1 (ff by), SA.x2 (ff elbow.x), SA.y2 (ff elbow.y), SA.stroke colBorderStrong, SA.strokeWidth upperMid ] []
        , line [ SA.x1 (ff bx), SA.y1 (ff (by - 2)), SA.x2 (ff elbow.x), SA.y2 (ff (elbow.y - 2)), SA.stroke colGold, SA.strokeWidth upperGold ] []

        -- 3. Forearm strut (elbow -> wrist)
        , line [ SA.x1 (ff elbow.x), SA.y1 (ff elbow.y), SA.x2 (ff wx), SA.y2 (ff wy), SA.stroke colInkMuted, SA.strokeWidth foreOuter ] []
        , line [ SA.x1 (ff elbow.x), SA.y1 (ff elbow.y), SA.x2 (ff wx), SA.y2 (ff wy), SA.stroke colSurface, SA.strokeWidth foreMid ] []
        , line [ SA.x1 (ff elbow.x), SA.y1 (ff elbow.y), SA.x2 (ff wx), SA.y2 (ff wy), SA.stroke colGold, SA.strokeWidth foreGold ] []

        -- 4. Shoulder & elbow joint pins
        , circle [ SA.cx (ff bx), SA.cy (ff by), SA.r shoulderR, SA.fill colSurface, SA.stroke colInkMuted, SA.strokeWidth "2" ] []
        , circle [ SA.cx (ff bx), SA.cy (ff by), SA.r pinR, SA.fill colGold ] []
        , circle [ SA.cx (ff elbow.x), SA.cy (ff elbow.y), SA.r elbowR, SA.fill colSurface, SA.stroke colInkMuted, SA.strokeWidth "2" ] []
        , circle [ SA.cx (ff elbow.x), SA.cy (ff elbow.y), SA.r pinR, SA.fill colGold ] []
        ]


viewFlipper : Flipper -> Float -> Svg msg
viewFlipper fl alpha =
    let
        tipX =
            fl.x + cos fl.angle * fl.length

        tipY =
            fl.y + sin fl.angle * fl.length
    in
    g [ SA.opacity (ff alpha), SA.strokeLinecap "round" ]
        [ line
            [ SA.x1 (ff fl.x)
            , SA.y1 (ff fl.y)
            , SA.x2 (ff tipX)
            , SA.y2 (ff tipY)
            , SA.stroke colInkMuted
            , SA.strokeWidth (ff (fl.radius * 2 + 2))
            ]
            []
        , line
            [ SA.x1 (ff fl.x)
            , SA.y1 (ff fl.y)
            , SA.x2 (ff tipX)
            , SA.y2 (ff tipY)
            , SA.stroke colGold
            , SA.strokeWidth (ff (fl.radius * 2 - 3))
            ]
            []
        , line
            [ SA.x1 (ff fl.x)
            , SA.y1 (ff (fl.y - 1))
            , SA.x2 (ff tipX)
            , SA.y2 (ff (tipY - 1))
            , SA.stroke colGoldBright
            , SA.strokeWidth "2"
            ]
            []
        , circle
            [ SA.cx (ff fl.x)
            , SA.cy (ff fl.y)
            , SA.r (ff (fl.radius * 0.78))
            , SA.fill colSurface
            , SA.stroke colInk
            , SA.strokeWidth "2"
            ]
            []
        ]


viewParticles : List Particle -> Svg msg
viewParticles particles =
    g []
        (List.map
            (\pt ->
                circle
                    [ SA.cx (ff pt.x)
                    , SA.cy (ff pt.y)
                    , SA.r (ff pt.size)
                    , SA.fill
                        (if pt.bright then
                            colGoldBright

                         else
                            colGold
                        )
                    , SA.opacity (ff (clampFloat 0 1 pt.life))
                    ]
                    []
            )
            particles
        )


viewBall : Ball -> Svg msg
viewBall b =
    let
        trailLen =
            max 1 (List.length b.trail)

        trailNodes =
            List.indexedMap
                (\idx tp ->
                    let
                        ratio =
                            toFloat (idx + 1) / toFloat trailLen
                    in
                    circle
                        [ SA.cx (ff tp.x)
                        , SA.cy (ff tp.y)
                        , SA.r (ff (b.r * (0.45 + ratio * 0.45)))
                        , SA.fill colGold
                        , SA.opacity (ff (ratio * 0.24))
                        ]
                        []
                )
                b.trail
    in
    g []
        (trailNodes
            ++ [ circle
                    [ SA.cx (ff b.x)
                    , SA.cy (ff b.y)
                    , SA.r (ff (b.r + 3.5))
                    , SA.fill colLampGlow
                    , SA.opacity "0.55"
                    ]
                    []
               , circle
                    [ SA.cx (ff b.x)
                    , SA.cy (ff b.y)
                    , SA.r (ff b.r)
                    , SA.fill "url(#pb-ball-grad)"
                    , SA.stroke colInk
                    , SA.strokeWidth "1.25"
                    ]
                    []
               ]
        )


viewFloaters : List Floater -> Svg msg
viewFloaters floaters =
    if List.isEmpty floaters then
        g [] []

    else
        g
            [ SA.fontFamily "ui-monospace, SFMono-Regular, \"JetBrains Mono\", Menlo, monospace"
            , SA.fontSize "11"
            , SA.fontWeight "700"
            , SA.textAnchor "middle"
            ]
            (List.map
                (\fo ->
                    text_
                        [ SA.x (ff fo.x)
                        , SA.y (ff fo.y)
                        , SA.fill colAccent
                        , SA.opacity (ff (clampFloat 0 1 fo.life))
                        ]
                        [ Svg.text fo.text ]
                )
                floaters
            )
