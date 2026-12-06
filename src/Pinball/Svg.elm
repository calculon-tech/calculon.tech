module Pinball.Svg exposing (viewCanvas)

import Html exposing (Html)
import Html.Attributes
import Pinball.Physics exposing (plungerBallY, plungerBottomY, plungerDividerX, plungerLaneCenterX, solveElbow)
import Pinball.Types
    exposing
        ( Ball
        , BallState(..)
        , Flipper
        , Floater
        , MascotBumper
        , Mode(..)
        , Model
        , Particle
        , Playfield
        , PopBumper
        , Rail
        , Side(..)
        , Target
        , Tunnel
        , clampFloat
        , easeOutCubic
        , plungerLaneWidth
        )
import Svg exposing (Svg, circle, defs, g, line, path, polyline, radialGradient, rect, stop, svg, text_)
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
        , viewPlungerLane model deployAlpha
        , if deployAlpha > 0.05 then
            viewTunnels model.tunnels model.ballState deployAlpha

          else
            g [] []
        , if deployAlpha > 0.05 then
            viewPopBumpers model.popBumpers deployAlpha

          else
            g [] []
        , if model.mode == Playing then
            viewHitHighlights model.targets model.mascotBumper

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


viewPopBumpers : List PopBumper -> Float -> Svg msg
viewPopBumpers bumpers deployAlpha =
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
                            , SA.stroke colGoldBright
                            , SA.strokeWidth "2.5"
                            , SA.opacity (ff (pb.hitFlash * 0.8))
                            ]
                            []

                      else
                        g [] []
                    , circle
                        [ SA.cx (ff pb.x)
                        , SA.cy (ff pb.y)
                        , SA.r (ff (pb.r + scaleBoost))
                        , SA.fill
                            (if pb.hitFlash > 0.2 then
                                colGoldBright

                             else
                                colPaneHeader
                            )
                        , SA.stroke colBorderStrong
                        , SA.strokeWidth "2.5"
                        ]
                        []
                    , circle
                        [ SA.cx (ff pb.x)
                        , SA.cy (ff pb.y)
                        , SA.r (ff ((pb.r + scaleBoost) * 0.72))
                        , SA.fill colGold
                        , SA.stroke colInk
                        , SA.strokeWidth "1.2"
                        ]
                        []
                    , text_
                        [ SA.x (ff pb.x)
                        , SA.y (ff (pb.y + 3))
                        , SA.fill colInk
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


viewHitHighlights : List Target -> Maybe MascotBumper -> Svg msg
viewHitHighlights targets maybeMascot =
    let
        targetNodes =
            targets
                |> List.filter (\tg -> tg.hitFlash > 0)
                |> List.map
                    (\tg ->
                        rect
                            [ SA.x (ff (tg.x - 1))
                            , SA.y (ff (tg.y - 1))
                            , SA.width (ff (tg.w + 2))
                            , SA.height (ff (tg.h + 2))
                            , SA.fill colGold
                            , SA.fillOpacity (ff (tg.hitFlash * 0.34))
                            , SA.stroke colGoldBright
                            , SA.strokeOpacity (ff (tg.hitFlash * 0.85))
                            , SA.strokeWidth "1.5"
                            ]
                            []
                    )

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
                                , SA.stroke colGold
                                , SA.strokeWidth "1.5"
                                , SA.strokeDasharray "4 3"
                                , SA.opacity "0.7"
                                ]
                                []
                            , text_
                                [ SA.x (ff mb.x)
                                , SA.y (ff (mb.y - mb.r - 8))
                                , SA.fill colGold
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
                                    , SA.stroke colGoldBright
                                    , SA.strokeWidth "3.5"
                                    , SA.opacity (ff (mb.hitFlash * 0.85))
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
    g [] (targetNodes ++ mascotNode)


viewArmsAndFlippers : Bool -> List Flipper -> Float -> Svg msg
viewArmsAndFlippers isDesktop flippers deployAlpha =
    g []
        (List.concatMap
            (\fl ->
                let
                    armNode =
                        if isDesktop then
                            [ viewMechanicalArm fl deployAlpha 1 ]

                        else if deployAlpha > 0.08 then
                            [ viewMechanicalArm fl deployAlpha deployAlpha ]

                        else
                            []
                in
                armNode ++ [ viewFlipper fl (0.86 + deployAlpha * 0.12) ]
            )
            flippers
        )


viewMechanicalArm : Flipper -> Float -> Float -> Svg msg
viewMechanicalArm fl deployAlpha outerAlpha =
    let
        isLeft =
            fl.side == LeftSide

        dir =
            if isLeft then
                1

            else
                -1

        bx =
            fl.baseX + dir * 10

        by =
            fl.baseY

        wx =
            fl.x

        wy =
            fl.y

        reach =
            sqrt ((fl.deployedX - bx) ^ 2 + (fl.deployedY - by) ^ 2)

        l1 =
            max 70 (reach * 0.56)

        l2 =
            max 66 (reach * 0.54)

        elbow =
            solveElbow bx by wx wy l1 l2 dir

        plateW =
            16

        plateH =
            44

        plateX =
            if isLeft then
                0

            else
                fl.baseX - plateW

        alpha =
            outerAlpha * (0.88 + deployAlpha * 0.12)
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
        , circle [ SA.cx (ff (plateX + plateW / 2)), SA.cy (ff (by - 14)), SA.r "2", SA.fill colInkSubtle ] []
        , circle [ SA.cx (ff (plateX + plateW / 2)), SA.cy (ff (by + 14)), SA.r "2", SA.fill colInkSubtle ] []

        -- 2. Upper arm beam (base -> elbow)
        , line [ SA.x1 (ff bx), SA.y1 (ff by), SA.x2 (ff elbow.x), SA.y2 (ff elbow.y), SA.stroke colInkMuted, SA.strokeWidth "11" ] []
        , line [ SA.x1 (ff bx), SA.y1 (ff by), SA.x2 (ff elbow.x), SA.y2 (ff elbow.y), SA.stroke colBorderStrong, SA.strokeWidth "6.5" ] []
        , line [ SA.x1 (ff bx), SA.y1 (ff (by - 2)), SA.x2 (ff elbow.x), SA.y2 (ff (elbow.y - 2)), SA.stroke colGold, SA.strokeWidth "1.6" ] []

        -- 3. Forearm strut (elbow -> wrist)
        , line [ SA.x1 (ff elbow.x), SA.y1 (ff elbow.y), SA.x2 (ff wx), SA.y2 (ff wy), SA.stroke colInkMuted, SA.strokeWidth "9" ] []
        , line [ SA.x1 (ff elbow.x), SA.y1 (ff elbow.y), SA.x2 (ff wx), SA.y2 (ff wy), SA.stroke colSurface, SA.strokeWidth "4.5" ] []
        , line [ SA.x1 (ff elbow.x), SA.y1 (ff elbow.y), SA.x2 (ff wx), SA.y2 (ff wy), SA.stroke colGold, SA.strokeWidth "1.4" ] []

        -- 4. Shoulder & elbow joint pins
        , circle [ SA.cx (ff bx), SA.cy (ff by), SA.r "6.5", SA.fill colSurface, SA.stroke colInkMuted, SA.strokeWidth "2" ] []
        , circle [ SA.cx (ff bx), SA.cy (ff by), SA.r "2.4", SA.fill colGold ] []
        , circle [ SA.cx (ff elbow.x), SA.cy (ff elbow.y), SA.r "6", SA.fill colSurface, SA.stroke colInkMuted, SA.strokeWidth "2" ] []
        , circle [ SA.cx (ff elbow.x), SA.cy (ff elbow.y), SA.r "2.4", SA.fill colGold ] []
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
