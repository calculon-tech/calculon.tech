module Pinball.Physics exposing
    ( StepOutcome
    , TableGeometry
    , buildGeometry
    , buildMascotGuards
    , computePlayfield
    , firePlunger
    , loadBallOnPlunger
    , plungerBallY
    , plungerBottomY
    , plungerDividerX
    , plungerLaneCenterX
    , rotateRollovers
    , segmentClosestPoint
    , solveElbow
    , spawnParticles
    , stepPhysics
    )

import Pinball.Rack exposing (pulseAllLeds, pulseLed)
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
        , Point
        , PopBumper
        , Rail
        , Rollover
        , Side(..)
        , Spinner
        , Target
        , Tunnel
        , clampFloat
        , easeOutCubic
        , lerp
        , nextBoardLightMode
        , nextRand
        , plungerLaneWidth
        , shrinkScale
        )


type alias StepOutcome =
    { model : Model
    , hitMascot : Bool
    , gameOver : Bool
    , triggeredNudge : Bool
    , newHighScore : Maybe Int
    , sfxEvents : List ( String, Int )
    }


type alias TableGeometry =
    { flippers : List Flipper
    , rails : List Rail
    , tunnels : List Tunnel
    , popBumpers : List PopBumper
    , rollovers : List Rollover
    , spinner : Spinner
    , lightRing : LightRing
    }


hypot : Float -> Float -> Float
hypot dx dy =
    sqrt (dx * dx + dy * dy)


plungerDividerX : Playfield -> Float
plungerDividerX pf =
    pf.tableRight - plungerLaneWidth


plungerLaneCenterX : Playfield -> Float
plungerLaneCenterX pf =
    pf.tableRight - plungerLaneWidth / 2


plungerBottomY : Playfield -> Float
plungerBottomY pf =
    pf.tableBottom - 180


plungerRestY : Playfield -> Float
plungerRestY pf =
    plungerBottomY pf - 68


plungerBallY : Playfield -> Float -> Float
plungerBallY pf charge =
    plungerRestY pf + clampFloat 0 1 charge * 32


segmentClosestPoint : Float -> Float -> Float -> Float -> Float -> Float -> Point
segmentClosestPoint px py ax ay bx by =
    let
        abx =
            bx - ax

        aby =
            by - ay

        lenSq =
            abx * abx + aby * aby

        t =
            if lenSq > 0 then
                clampFloat 0 1 (((px - ax) * abx + (py - ay) * aby) / lenSq)

            else
                0
    in
    { x = ax + abx * t
    , y = ay + aby * t
    }


solveElbow : Float -> Float -> Float -> Float -> Float -> Float -> Float -> Point
solveElbow bx by wx wy l1Raw l2Raw bendSign =
    let
        dx =
            wx - bx

        dy =
            wy - by

        dRaw =
            hypot dx dy

        maxReach =
            max 10 (l1Raw + l2Raw - 2)

        ( l1, l2 ) =
            if dRaw > maxReach then
                ( l1Raw * (dRaw / maxReach), l2Raw * (dRaw / maxReach) )

            else
                ( l1Raw, l2Raw )

        minReach =
            abs (l1 - l2) + 2

        d =
            max dRaw minReach

        a =
            (l1 * l1 - l2 * l2 + d * d) / (2 * d)

        hSq =
            max 0 (l1 * l1 - a * a)

        h =
            sqrt hSq

        mx =
            bx + (a * dx) / d

        my =
            by + (a * dy) / d
    in
    { x = mx - (h * dy * bendSign) / d
    , y = my + (h * dx * bendSign) / d
    }


computePlayfield : Float -> Float -> Bool -> Bool -> Playfield
computePlayfield w h isDesktop playing =
    let
        statusH =
            36
    in
    if isDesktop then
        let
            baseTermW =
                min 820 (w - 240)

            shrunkTermW =
                toFloat (round (baseTermW * shrinkScale))

            tableW =
                clampFloat 540 (min 680 (w - 420)) (shrunkTermW + 64)

            tableLeft =
                toFloat (round ((w - tableW) / 2))

            tableRight =
                tableLeft + tableW

            tableTop =
                14

            tableBottom =
                toFloat (round (h - statusH - 12))

            idleWingW =
                max 0 (toFloat (floor ((w - baseTermW) / 2 - 10)))

            playLeftW =
                max 0 (toFloat (floor (tableLeft - 12)))

            playRightW =
                max 0 (toFloat (floor (w - tableRight - 12)))
        in
        { width = w
        , height = h
        , statusH = statusH
        , leftWingW =
            if playing then
                playLeftW

            else
                idleWingW
        , rightWingW =
            if playing then
                playRightW

            else
                idleWingW
        , idleWingW = idleWingW
        , tableLeft = tableLeft
        , tableRight = tableRight
        , tableTop = tableTop
        , tableBottom = tableBottom
        }

    else
        { width = w
        , height = h
        , statusH = statusH
        , leftWingW = 0
        , rightWingW = 0
        , idleWingW = 0
        , tableLeft = 8
        , tableRight = w - 8
        , tableTop = 52
        , tableBottom = toFloat (round (h - statusH - 10))
        }


buildMascotGuards : Maybe MascotBumper -> List Rail
buildMascotGuards maybeMascot =
    case maybeMascot of
        Nothing ->
            []

        Just mb ->
            [ -- Bottom-left angled deflector rail
              { ax = mb.x - mb.r - 16
              , ay = mb.y + mb.r + 4
              , bx = mb.x - mb.r * 0.35
              , by = mb.y + mb.r + 22
              , isSlingshot = False
              }
            , -- Right-side angled deflector rail forming narrow skill-shot channel
              { ax = mb.x + mb.r + 22
              , ay = mb.y - mb.r * 0.25
              , bx = mb.x + mb.r + 12
              , by = mb.y + mb.r + 12
              , isSlingshot = False
              }
            ]


buildGeometry : Playfield -> Bool -> Float -> List Flipper -> List Rollover -> Maybe Spinner -> Maybe LightRing -> TableGeometry
buildGeometry pf isDesktop deploy prevFlippers prevRollovers prevSpinner prevLightRing =
    let
        w =
            pf.width

        tl =
            pf.tableLeft

        tr =
            pf.tableRight

        playRight =
            plungerDividerX pf

        tt =
            pf.tableTop

        tb =
            pf.tableBottom

        centerX =
            (tl + tr) / 2

        playCenterX =
            (tl + playRight) / 2

        playW =
            tr - tl

        eased =
            easeOutCubic deploy

        cfg =
            if isDesktop then
                let
                    fLen =
                        clampFloat 98 124 (playW * 0.21)

                    dGap =
                        toFloat (round (fLen + 25))

                    pLen =
                        clampFloat 62 92 (pf.idleWingW * 0.44)

                    pX =
                        clampFloat 48 (max 54 (pf.idleWingW - pLen * 0.65)) (pf.idleWingW * 0.42)
                in
                { flipperLen = fLen
                , drainHalfGap = dGap
                , deployedY = tb - 44
                , parkedLen = pLen
                , parkedY = tb - 92
                , parkedLeftX = pX
                , parkedRightX = w - pX
                }

            else
                let
                    fLen =
                        clampFloat 68 112 (playW * 0.34)

                    dGap =
                        toFloat (round (fLen + 19))

                    pLen =
                        clampFloat 64 90 (playW * 0.25)

                    pX =
                        clampFloat 22 32 (playW * 0.08)
                in
                { flipperLen = fLen
                , drainHalfGap = dGap
                , deployedY = tb - 38
                , parkedLen = pLen
                , parkedY = tb - 76
                , parkedLeftX = pX
                , parkedRightX = w - pX
                }

        deployedLeftX =
            centerX - cfg.drainHalfGap

        deployedRightX =
            centerX + cfg.drainHalfGap

        prevLeftAngle =
            prevFlippers
                |> List.filter (\f -> f.side == LeftSide)
                |> List.head
                |> Maybe.map .angle
                |> Maybe.withDefault 0.4

        prevRightAngle =
            prevFlippers
                |> List.filter (\f -> f.side == RightSide)
                |> List.head
                |> Maybe.map .angle
                |> Maybe.withDefault (pi - 0.4)

        rad =
            if isDesktop then
                8

            else
                9

        leftFlipper =
            { side = LeftSide
            , baseX = 0
            , baseY = tb - 122
            , parkedX = cfg.parkedLeftX
            , parkedY = cfg.parkedY
            , parkedLen = cfg.parkedLen
            , deployedX = deployedLeftX
            , deployedY = cfg.deployedY
            , deployedLen = cfg.flipperLen
            , x = lerp cfg.parkedLeftX deployedLeftX eased
            , y = lerp cfg.parkedY cfg.deployedY eased
            , length = lerp cfg.parkedLen cfg.flipperLen eased
            , radius = rad
            , restAngle = 0.4
            , activeAngle = -0.54
            , angle = prevLeftAngle
            , omega = 0
            }

        rightFlipper =
            { side = RightSide
            , baseX = w
            , baseY = tb - 122
            , parkedX = cfg.parkedRightX
            , parkedY = cfg.parkedY
            , parkedLen = cfg.parkedLen
            , deployedX = deployedRightX
            , deployedY = cfg.deployedY
            , deployedLen = cfg.flipperLen
            , x = lerp cfg.parkedRightX deployedRightX eased
            , y = lerp cfg.parkedY cfg.deployedY eased
            , length = lerp cfg.parkedLen cfg.flipperLen eased
            , radius = rad
            , restAngle = pi - 0.4
            , activeAngle = pi + 0.54
            , angle = prevRightAngle
            , omega = 0
            }

        corner =
            if isDesktop then
                62

            else
                42

        chuteDrop =
            if isDesktop then
                82

            else
                66

        pBottom =
            plungerBottomY pf

        rolloverY =
            tt
                + (if isDesktop then
                    36

                   else
                    28
                  )

        rolloverSpacing =
            if isDesktop then
                52

            else
                38

        rolloverR =
            if isDesktop then
                14

            else
                11

        guideHalfH =
            if isDesktop then
                14

            else
                11

        rails =
            [ -- Symmetric left & right flipper inlane chutes (below the plunger housing)
              { ax = tl, ay = cfg.deployedY - chuteDrop, bx = deployedLeftX - 3, by = cfg.deployedY - 2, isSlingshot = False }
            , { ax = tr, ay = cfg.deployedY - chuteDrop, bx = deployedRightX + 3, by = cfg.deployedY - 2, isSlingshot = False }
            , -- Top corner arches
              { ax = tl, ay = tt + corner, bx = tl + corner, by = tt, isSlingshot = False }
            , { ax = tr - corner, ay = tt, bx = tr, by = tt + corner, isSlingshot = False }
            , -- Upper-arch rollover lane divider guide-posts
              { ax = playCenterX - rolloverSpacing / 2, ay = rolloverY - guideHalfH, bx = playCenterX - rolloverSpacing / 2, by = rolloverY + guideHalfH, isSlingshot = False }
            , { ax = playCenterX + rolloverSpacing / 2, ay = rolloverY - guideHalfH, bx = playCenterX + rolloverSpacing / 2, by = rolloverY + guideHalfH, isSlingshot = False }
            , -- Inner plunger-lane divider wall & floor (cleanly above the right arm)
              { ax = playRight, ay = tt + corner + 22, bx = playRight, by = pBottom, isSlingshot = False }
            , { ax = playRight, ay = pBottom, bx = tr, by = pBottom, isSlingshot = False }
            , -- Left & right slingshots (above plunger floor)
              { ax = tl, ay = pBottom - 74, bx = tl + 14, by = pBottom - 40, isSlingshot = True }
            , { ax = tl + 14, ay = pBottom - 40, bx = tl, by = pBottom - 6, isSlingshot = True }
            , { ax = playRight, ay = pBottom - 74, bx = playRight - 14, by = pBottom - 40, isSlingshot = True }
            , { ax = playRight - 14, ay = pBottom - 40, bx = playRight, by = pBottom - 6, isSlingshot = True }
            ]

        tunnelY =
            tt + (tb - tt) * 0.33

        tunnelInset =
            if isDesktop then
                28

            else
                22

        tunnelR =
            if isDesktop then
                14

            else
                12

        tunnels =
            [ { x = tl + tunnelInset
              , y = tunnelY
              , r = tunnelR
              , label = "TTY1"
              , pulse = 0
              }
            , { x = playRight - tunnelInset
              , y = tunnelY
              , r = tunnelR
              , label = "TTY2"
              , pulse = 0
              }
            ]

        bumperY =
            tb
                - (if isDesktop then
                    245

                   else
                    198
                  )

        bumperR =
            if isDesktop then
                18

            else
                14

        popBumpers =
            [ { x = tl + playW * 0.2
              , y = bumperY
              , r = bumperR
              , hitFlash = 0
              }
            , { x = playRight - playW * 0.2
              , y = bumperY
              , r = bumperR
              , hitFlash = 0
              }
            ]

        prevRolloverAt idx =
            prevRollovers |> List.drop idx |> List.head

        mkRollover idx rx label mode =
            let
                prev =
                    prevRolloverAt idx
            in
            { x = rx
            , y = rolloverY
            , r = rolloverR
            , label = label
            , lit = Maybe.map .lit prev |> Maybe.withDefault False
            , pulse = Maybe.map .pulse prev |> Maybe.withDefault 0
            , cooldown = Maybe.map .cooldown prev |> Maybe.withDefault 0
            , mode = mode
            }

        rollovers =
            [ mkRollover 0 (playCenterX - rolloverSpacing) "R" LightAmber
            , mkRollover 1 playCenterX "G" LightEmerald
            , mkRollover 2 (playCenterX + rolloverSpacing) "B" LightCyan
            ]

        spinner : Spinner
        spinner =
            { x =
                tl
                    + (if isDesktop then
                        42

                       else
                        30
                      )
            , y = tt + (tb - tt) * 0.54
            , halfW =
                if isDesktop then
                    18

                else
                    14
            , angle = Maybe.map .angle prevSpinner |> Maybe.withDefault 0
            , spinVel = Maybe.map .spinVel prevSpinner |> Maybe.withDefault 0
            , spinAccum = Maybe.map .spinAccum prevSpinner |> Maybe.withDefault 0
            , pulse = Maybe.map .pulse prevSpinner |> Maybe.withDefault 0
            , cooldown = Maybe.map .cooldown prevSpinner |> Maybe.withDefault 0
            }

        lightRing : LightRing
        lightRing =
            { x = playCenterX
            , y =
                tb
                    - (if isDesktop then
                        176

                       else
                        138
                      )
            , r =
                if isDesktop then
                    46

                else
                    35
            , litCount = Maybe.map .litCount prevLightRing |> Maybe.withDefault 0
            , rank = Maybe.map .rank prevLightRing |> Maybe.withDefault 1
            , mode = Maybe.map .mode prevLightRing |> Maybe.withDefault LightAmber
            , waveTimer = Maybe.map .waveTimer prevLightRing |> Maybe.withDefault 0
            , showTimer = Maybe.map .showTimer prevLightRing |> Maybe.withDefault 0
            , wordProgress = Maybe.map .wordProgress prevLightRing |> Maybe.withDefault 0
            }
    in
    { flippers = [ leftFlipper, rightFlipper ]
    , rails = rails
    , tunnels = tunnels
    , popBumpers = popBumpers
    , rollovers = rollovers
    , spinner = spinner
    , lightRing = lightRing
    }


rotateRollovers : Side -> List Rollover -> List Rollover
rotateRollovers side rollovers =
    case rollovers of
        [ r1, r2, r3 ] ->
            case side of
                LeftSide ->
                    [ { r1 | lit = r2.lit }
                    , { r2 | lit = r3.lit }
                    , { r3 | lit = r1.lit }
                    ]

                RightSide ->
                    [ { r1 | lit = r3.lit }
                    , { r2 | lit = r1.lit }
                    , { r3 | lit = r2.lit }
                    ]

        _ ->
            rollovers


spawnParticles : Float -> Float -> Int -> Bool -> Int -> List Particle -> ( List Particle, Int )
spawnParticles x y count bright seed existing =
    let
        go remaining curSeed acc =
            if remaining <= 0 then
                ( acc, curSeed )

            else
                let
                    ( r1, s1 ) =
                        nextRand curSeed

                    ( r2, s2 ) =
                        nextRand s1

                    ( r3, s3 ) =
                        nextRand s2

                    ang =
                        r1 * 2 * pi

                    sp =
                        55 + r2 * 190

                    pt =
                        { x = x
                        , y = y
                        , vx = cos ang * sp
                        , vy = sin ang * sp
                        , life = 1
                        , size = 1.5 + r3 * 2.5
                        , bright = bright
                        }
                in
                go (remaining - 1) s3 (pt :: acc)
    in
    go count seed existing


loadBallOnPlunger : Model -> Model
loadBallOnPlunger model =
    let
        pf =
            model.playfield

        newBall : Ball
        newBall =
            { x = plungerLaneCenterX pf
            , y = plungerBallY pf 0
            , vx = 0
            , vy = 0
            , r = 8.5
            , trail = []
            , exitedLane = False
            , tunnelCooldown = 0
            }
    in
    { model
        | ball = Just newBall
        , ballState = OnPlunger
        , plungerCharge = 0
        , plungerHeld = False
        , stuckTimer = 0
        , relaunchTimer = 0
    }


firePlunger : Model -> Model
firePlunger model =
    if model.mode /= Playing || model.ballState /= OnPlunger then
        { model | plungerHeld = False }

    else
        let
            pf =
                model.playfield

            charge =
                clampFloat 0 1 model.plungerCharge

            bx =
                plungerLaneCenterX pf

            by =
                plungerBallY pf charge

            vy =
                -(860 + charge * 460)

            ( nextParticles, nextSeed ) =
                spawnParticles bx (by + 8) 12 True model.seed model.particles

            firedBall : Ball
            firedBall =
                { x = bx
                , y = by
                , vx = 0
                , vy = vy
                , r = 8.5
                , trail = []
                , exitedLane = False
                , tunnelCooldown = 0
                }
        in
        { model
            | ball = Just firedBall
            , ballState = InPlay
            , plungerCharge = 0
            , plungerHeld = False
            , stuckTimer = 0
            , seed = nextSeed
            , particles = nextParticles
            , leds = pulseLed "10G" model.nowMs model.leds
        }


awardPoints : Int -> Float -> Float -> String -> Maybe String -> StepOutcome -> StepOutcome
awardPoints basePoints x y wordLabel maybePopup outcome =
    let
        m =
            outcome.model

        newCombo =
            if m.nowMs - m.lastHitMs < 1400 then
                min 5 (m.combo + 1)

            else
                1

        pts =
            basePoints * newCombo

        newScore =
            m.score + pts

        ( newHigh, highChanged ) =
            if newScore > m.highScore then
                ( newScore, Just newScore )

            else
                ( m.highScore, outcome.newHighScore )

        cleanWord =
            wordLabel
                |> String.words
                |> String.join " "
                |> String.left 14
                |> (\s ->
                        if String.isEmpty s then
                            "hit"

                        else
                            s
                   )

        newHitLog =
            List.take 5 ({ word = cleanWord, pts = pts } :: m.hitLog)

        popupText =
            case maybePopup of
                Just custom ->
                    custom

                Nothing ->
                    "+" ++ String.fromInt pts

        floater : Floater
        floater =
            { x = x
            , y = y - 6
            , vy = -42
            , life = 1
            , text = popupText
            }
    in
    { outcome
        | model =
            { m
                | combo = newCombo
                , lastHitMs = m.nowMs
                , score = newScore
                , highScore = newHigh
                , hits = m.hits + 1
                , hitLog = newHitLog
                , floaters = floater :: m.floaters
            }
        , newHighScore = highChanged
    }


stepPhysics : Float -> Model -> StepOutcome
stepPhysics dt model0 =
    let
        nextDeploy =
            if model0.reducedMotion then
                model0.deployTarget

            else
                let
                    rate =
                        1 / 0.36
                in
                if model0.deploy < model0.deployTarget then
                    min model0.deployTarget (model0.deploy + dt * rate)

                else if model0.deploy > model0.deployTarget then
                    max model0.deployTarget (model0.deploy - dt * rate)

                else
                    model0.deploy

        eased =
            easeOutCubic nextDeploy

        deployedFlippers =
            List.map
                (\fl ->
                    { fl
                        | x = lerp fl.parkedX fl.deployedX eased
                        , y = lerp fl.parkedY fl.deployedY eased
                        , length = lerp fl.parkedLen fl.deployedLen eased
                    }
                )
                model0.flippers

        playing =
            model0.mode == Playing

        nextPlaySeconds =
            if playing then
                model0.playSeconds + dt

            else
                model0.playSeconds

        shouldNudge =
            playing
                && nextPlaySeconds
                >= 30
                && not model0.nudged
                && not model0.submitOptIn
                && model0.globalYou
                == Nothing

        -- Update plunger charge when holding launcher on plunger
        ( nextCharge, ballOnPlunger ) =
            if playing && model0.ballState == OnPlunger then
                let
                    ch =
                        if model0.plungerHeld then
                            min 1 (model0.plungerCharge + dt * 0.95)

                        else
                            max 0 (model0.plungerCharge - dt * 4.5)

                    pf =
                        model0.playfield

                    bUpdated =
                        Just
                            { x = plungerLaneCenterX pf
                            , y = plungerBallY pf ch
                            , vx = 0
                            , vy = 0
                            , r = 8.5
                            , trail = []
                            , exitedLane = False
                            , tunnelCooldown = 0
                            }
                in
                ( ch, bUpdated )

            else
                ( model0.plungerCharge, model0.ball )

        model1 =
            { model0
                | deploy = nextDeploy
                , flippers = deployedFlippers
                , playSeconds = nextPlaySeconds
                , plungerCharge = nextCharge
                , ball = ballOnPlunger
                , nudged = model0.nudged || shouldNudge
                , showNudge = model0.showNudge || shouldNudge
                , leds =
                    if shouldNudge then
                        pulseLed "ACT" model0.nowMs model0.leds

                    else
                        model0.leds
            }

        initOutcome : StepOutcome
        initOutcome =
            { model = model1
            , hitMascot = False
            , gameOver = False
            , triggeredNudge = shouldNudge
            , newHighScore = Nothing
            , sfxEvents = []
            }

        afterTunnel =
            stepTunnelTravel dt initOutcome

        afterSpinner =
            stepSpinner dt afterTunnel

        sdt =
            dt / 4

        afterSubsteps =
            afterSpinner
                |> runSubstep sdt
                |> runSubstep sdt
                |> runSubstep sdt
                |> runSubstep sdt

        afterTrailAndStuck =
            updateBallTrailAndStuck dt afterSubsteps

        mFinal =
            afterTrailAndStuck.model

        decayedBall =
            Maybe.map
                (\b -> { b | tunnelCooldown = max 0 (b.tunnelCooldown - dt) })
                mFinal.ball

        decayedTargets =
            List.map
                (\tg ->
                    { tg
                        | hitFlash = max 0 (tg.hitFlash - dt * 2.6)
                        , cooldown = max 0 (tg.cooldown - dt)
                        , kick = max 0 (tg.kick - dt * 4.5)
                    }
                )
                mFinal.targets

        decayedMascot =
            Maybe.map
                (\mb -> { mb | hitFlash = max 0 (mb.hitFlash - dt * 2.5) })
                mFinal.mascotBumper

        decayedPopBumpers =
            List.map
                (\pb -> { pb | hitFlash = max 0 (pb.hitFlash - dt * 3.2) })
                mFinal.popBumpers

        decayedTunnels =
            List.map
                (\tn -> { tn | pulse = max 0 (tn.pulse - dt * 2.0) })
                mFinal.tunnels

        decayedRollovers =
            List.map
                (\rv ->
                    { rv
                        | pulse = max 0 (rv.pulse - dt * 2.4)
                        , cooldown = max 0 (rv.cooldown - dt)
                    }
                )
                mFinal.rollovers

        sp0 =
            mFinal.spinner

        decayedSpinner =
            { sp0
                | pulse = max 0 (sp0.pulse - dt * 2.4)
                , cooldown = max 0 (sp0.cooldown - dt)
            }

        lr0 =
            mFinal.lightRing

        decayedLightRing =
            { lr0
                | waveTimer = max 0 (lr0.waveTimer - dt)
                , showTimer = max 0 (lr0.showTimer - dt)
            }

        decayedParticles =
            List.filterMap
                (\pt ->
                    let
                        nextLife =
                            pt.life - dt * 2.4
                    in
                    if nextLife <= 0 then
                        Nothing

                    else
                        Just
                            { pt
                                | x = pt.x + pt.vx * dt
                                , y = pt.y + pt.vy * dt
                                , vy = pt.vy + 320 * dt
                                , life = nextLife
                            }
                )
                mFinal.particles

        decayedFloaters =
            List.filterMap
                (\fo ->
                    let
                        nextLife =
                            fo.life - dt * 1.6
                    in
                    if nextLife <= 0 then
                        Nothing

                    else
                        Just
                            { fo
                                | y = fo.y + fo.vy * dt
                                , life = nextLife
                            }
                )
                mFinal.floaters
    in
    { afterTrailAndStuck
        | model =
            { mFinal
                | ball = decayedBall
                , targets = decayedTargets
                , mascotBumper = decayedMascot
                , popBumpers = decayedPopBumpers
                , tunnels = decayedTunnels
                , rollovers = decayedRollovers
                , spinner = decayedSpinner
                , lightRing = decayedLightRing
                , particles = decayedParticles
                , floaters = decayedFloaters
            }
    }


stepSpinner : Float -> StepOutcome -> StepOutcome
stepSpinner dt outcome =
    let
        m =
            outcome.model

        sp =
            m.spinner
    in
    if abs sp.spinVel < 0.01 then
        outcome

    else
        let
            nextAngle =
                sp.angle + sp.spinVel * dt

            nextVel =
                if abs sp.spinVel < 0.4 then
                    0

                else
                    sp.spinVel * max 0 (1 - 2.2 * dt)
        in
        if m.mode == Playing && sp.spinVel > 0.5 then
            let
                nextAccum =
                    sp.spinAccum + abs sp.spinVel * dt
            in
            if nextAccum >= pi then
                let
                    ( nextParts, nextSeed ) =
                        spawnParticles sp.x sp.y 3 True m.seed m.particles

                    updatedSpinner =
                        { sp
                            | angle = nextAngle
                            , spinVel = nextVel
                            , spinAccum = nextAccum - pi
                        }

                    baseOutcome =
                        { outcome
                            | model =
                                { m
                                    | spinner = updatedSpinner
                                    , particles = nextParts
                                    , seed = nextSeed
                                    , leds = pulseLed "10G" m.nowMs m.leds
                                }
                        }

                    afterPts =
                        awardPoints 15 sp.x (sp.y - 12) "SPINNER" Nothing baseOutcome
                in
                { afterPts | sfxEvents = afterPts.sfxEvents ++ [ ( "spinner", afterPts.model.combo ) ] }

            else
                { outcome
                    | model =
                        { m
                            | spinner =
                                { sp
                                    | angle = nextAngle
                                    , spinVel = nextVel
                                    , spinAccum = nextAccum
                                }
                        }
                }

        else
            { outcome
                | model =
                    { m
                        | spinner =
                            { sp
                                | angle = nextAngle
                                , spinVel = nextVel
                                , spinAccum = 0
                            }
                    }
            }


advanceLightRing : Int -> StepOutcome -> StepOutcome
advanceLightRing delta outcome =
    let
        m =
            outcome.model

        lr =
            m.lightRing

        nextLit =
            lr.litCount + delta
    in
    if nextLit >= 8 then
        let
            nextCombo =
                if m.nowMs - m.lastHitMs < 1400 then
                    min 5 (m.combo + 1)

                else
                    1

            ( nextParts, nextSeed ) =
                spawnParticles lr.x lr.y 22 True m.seed m.particles

            nextRing =
                { lr
                    | litCount = 0
                    , rank = lr.rank + 1
                    , mode = nextBoardLightMode lr.mode
                    , showTimer = 2.6
                    , waveTimer = 1.0
                }

            updatedOutcome =
                { outcome
                    | model =
                        { m
                            | lightRing = nextRing
                            , particles = nextParts
                            , seed = nextSeed
                            , leds = pulseAllLeds m.nowMs m.leds
                        }
                }

            afterPoints =
                awardPoints
                    250
                    lr.x
                    (lr.y - lr.r)
                    "LIGHT SHOW"
                    (Just ("LIGHT SHOW +" ++ String.fromInt (250 * nextCombo)))
                    updatedOutcome
        in
        { afterPoints | sfxEvents = afterPoints.sfxEvents ++ [ ( "lightshow", afterPoints.model.combo ) ] }

    else
        { outcome
            | model =
                { m
                    | lightRing = { lr | litCount = nextLit }
                }
        }


stepTunnelTravel : Float -> StepOutcome -> StepOutcome
stepTunnelTravel dt outcome =
    let
        m =
            outcome.model
    in
    if m.mode /= Playing then
        outcome

    else
        case m.ballState of
            InTunnel info ->
                let
                    rem =
                        info.timer - dt
                in
                if rem <= 0 then
                    let
                        exitTunnel =
                            m.tunnels
                                |> List.drop info.exitIdx
                                |> List.head
                                |> Maybe.withDefault { x = (m.playfield.tableLeft + plungerDividerX m.playfield) / 2, y = m.playfield.tableTop + 140, r = 14, label = "TTY", pulse = 1 }

                        ( r1, s1 ) =
                            nextRand m.seed

                        ( r2, s2 ) =
                            nextRand s1

                        kickDirX =
                            if info.exitIdx == 0 then
                                1

                            else
                                -1

                        vx =
                            kickDirX * (270 + r1 * 130)

                        vy =
                            -(140 + r2 * 140)

                        ( nextParts, s3 ) =
                            spawnParticles exitTunnel.x exitTunnel.y 14 True s2 m.particles

                        pulsedTunnels =
                            List.indexedMap
                                (\i tn ->
                                    if i == info.exitIdx then
                                        { tn | pulse = 1 }

                                    else
                                        tn
                                )
                                m.tunnels

                        ejectedBall : Ball
                        ejectedBall =
                            { x = exitTunnel.x
                            , y = exitTunnel.y
                            , vx = vx
                            , vy = vy
                            , r = 8.5
                            , trail = []
                            , exitedLane = True
                            , tunnelCooldown = 0.75
                            }
                    in
                    { outcome
                        | model =
                            { m
                                | ball = Just ejectedBall
                                , ballState = InPlay
                                , tunnels = pulsedTunnels
                                , particles = nextParts
                                , seed = s3
                                , leds = pulseLed "10G" m.nowMs m.leds
                            }
                    }

                else
                    { outcome
                        | model =
                            { m
                                | ballState = InTunnel { info | timer = rem }
                            }
                    }

            _ ->
                outcome


runSubstep : Float -> StepOutcome -> StepOutcome
runSubstep sdt outcome =
    let
        m0 =
            outcome.model

        playing =
            m0.mode == Playing

        steppedFlippers =
            List.map
                (\f ->
                    let
                        pressed =
                            playing
                                && (case f.side of
                                        LeftSide ->
                                            m0.leftPressed

                                        RightSide ->
                                            m0.rightPressed
                                   )

                        target =
                            if pressed then
                                f.activeAngle

                            else
                                f.restAngle

                        diff =
                            target - f.angle

                        speed =
                            if pressed then
                                24

                            else
                                13

                        step =
                            clampFloat (-speed * sdt) (speed * sdt) diff

                        nextAngle =
                            f.angle + step
                    in
                    { f
                        | angle = nextAngle
                        , omega = (nextAngle - f.angle) / sdt
                    }
                )
                m0.flippers

        m1 =
            { m0 | flippers = steppedFlippers }
    in
    if not playing || outcome.gameOver then
        { outcome | model = m1 }

    else
        case m1.ballState of
            OnPlunger ->
                { outcome | model = m1 }

            InTunnel _ ->
                { outcome | model = m1 }

            InPlay ->
                case m1.ball of
                    Nothing ->
                        if m1.relaunchTimer > 0 then
                            let
                                nextTimer =
                                    m1.relaunchTimer - sdt
                            in
                            if nextTimer <= 0 && m1.balls > 0 then
                                { outcome | model = loadBallOnPlunger m1 }

                            else
                                { outcome | model = { m1 | relaunchTimer = nextTimer } }

                        else
                            { outcome | model = m1 }

                    Just b0 ->
                        let
                            pf =
                                m1.playfield

                            corner =
                                if m1.isDesktop then
                                    62

                                else
                                    42

                            -- Lighter gravity while traveling up the plunger lane so even a quick tap clears tall screens
                            gravity =
                                if not b0.exitedLane then
                                    360

                                else
                                    760

                            vy1 =
                                (b0.vy + gravity * sdt) * (0.998 ^ (sdt * 60))

                            -- Gentle leftward arch deflection at the top-right corner
                            archKickX =
                                if not b0.exitedLane && b0.y < pf.tableTop + corner + 28 then
                                    -520 * sdt

                                else
                                    0

                            vx1 =
                                (b0.vx + archKickX) * (0.996 ^ (sdt * 60))

                            bMoved =
                                { b0
                                    | x = b0.x + vx1 * sdt
                                    , y = b0.y + vy1 * sdt
                                    , vx = vx1
                                    , vy = vy1
                                }
                        in
                        { outcome | model = { m1 | ball = Just bMoved } }
                            |> collideWalls
                            |> collideRails
                            |> collideFlippers
                            |> collidePopBumpers
                            |> collideMascot
                            |> collideTunnels
                            |> collideRollovers
                            |> collideSpinner
                            |> collideTargets
                            |> capSpeedAndCheckDrain


collideWalls : StepOutcome -> StepOutcome
collideWalls outcome =
    let
        m =
            outcome.model

        pf =
            m.playfield

        playRight =
            plungerDividerX pf
    in
    case m.ball of
        Nothing ->
            outcome

        Just b0 ->
            let
                -- Mark ball as having exited the plunger lane once it clears the divider into the main playfield
                bExit =
                    if not b0.exitedLane && b0.x < playRight - b0.r - 2 then
                        { b0 | exitedLane = True }

                    else
                        b0

                rightBound =
                    if bExit.exitedLane then
                        playRight

                    else
                        pf.tableRight

                ( b1, leds1 ) =
                    if bExit.x - bExit.r < pf.tableLeft then
                        ( { bExit | x = pf.tableLeft + bExit.r, vx = abs bExit.vx * 0.88 }
                        , pulseLed "PORT" m.nowMs m.leds
                        )

                    else if bExit.x + bExit.r > rightBound then
                        ( { bExit | x = rightBound - bExit.r, vx = -(abs bExit.vx) * 0.88 }
                        , pulseLed "PORT" m.nowMs m.leds
                        )

                    else
                        ( bExit, m.leds )

                ( b2, leds2 ) =
                    if b1.y - b1.r < pf.tableTop then
                        ( { b1 | y = pf.tableTop + b1.r, vy = abs b1.vy * 0.88 }
                        , pulseLed "10G" m.nowMs leds1
                        )

                    else
                        ( b1, leds1 )
            in
            { outcome | model = { m | ball = Just b2, leds = leds2 } }


collideRails : StepOutcome -> StepOutcome
collideRails outcome =
    let
        m0 =
            outcome.model
    in
    case m0.ball of
        Nothing ->
            outcome

        Just initialBall ->
            let
                allRails =
                    m0.rails ++ m0.mascotGuards

                res =
                    List.foldl
                        (\rail acc ->
                            let
                                b =
                                    acc.ball

                                cp =
                                    segmentClosestPoint b.x b.y rail.ax rail.ay rail.bx rail.by

                                dx =
                                    b.x - cp.x

                                dy =
                                    b.y - cp.y

                                dist =
                                    hypot dx dy

                                minDist =
                                    b.r + 3
                            in
                            if dist < minDist && dist > 0.0001 then
                                let
                                    nx =
                                        dx / dist

                                    ny =
                                        dy / dist

                                    bx =
                                        cp.x + nx * minDist

                                    by =
                                        cp.y + ny * minDist

                                    vn =
                                        b.vx * nx + b.vy * ny
                                in
                                if vn < 0 then
                                    let
                                        restitution =
                                            if rail.isSlingshot then
                                                1.98

                                            else
                                                1.82

                                        bNext =
                                            { b
                                                | x = bx
                                                , y = by
                                                , vx = b.vx - restitution * vn * nx
                                                , vy = b.vy - restitution * vn * ny
                                            }
                                    in
                                    if rail.isSlingshot then
                                        let
                                            ( nextParts, nextSd ) =
                                                spawnParticles cp.x cp.y 5 True acc.seed acc.particles
                                        in
                                        { ball = bNext
                                        , particles = nextParts
                                        , seed = nextSd
                                        , leds = pulseLed "ACT" m0.nowMs acc.leds
                                        , sfx = acc.sfx ++ [ ( "slingshot", m0.combo ) ]
                                        }

                                    else
                                        { acc | ball = bNext }

                                else
                                    { acc | ball = { b | x = bx, y = by } }

                            else
                                acc
                        )
                        { ball = initialBall, particles = m0.particles, seed = m0.seed, leds = m0.leds, sfx = outcome.sfxEvents }
                        allRails
            in
            { outcome
                | model =
                    { m0
                        | ball = Just res.ball
                        , particles = res.particles
                        , seed = res.seed
                        , leds = res.leds
                    }
                , sfxEvents = res.sfx
            }


collideFlippers : StepOutcome -> StepOutcome
collideFlippers outcome =
    let
        m0 =
            outcome.model
    in
    case m0.ball of
        Nothing ->
            outcome

        Just initialBall ->
            let
                res =
                    List.foldl
                        (\fl acc ->
                            let
                                b =
                                    acc.ball

                                tipX =
                                    fl.x + cos fl.angle * fl.length

                                tipY =
                                    fl.y + sin fl.angle * fl.length

                                fcp =
                                    segmentClosestPoint b.x b.y fl.x fl.y tipX tipY

                                fdx =
                                    b.x - fcp.x

                                fdy =
                                    b.y - fcp.y

                                fdist =
                                    hypot fdx fdy

                                fMin =
                                    b.r + fl.radius
                            in
                            if fdist < fMin && fdist > 0.0001 then
                                let
                                    fnx =
                                        fdx / fdist

                                    fny =
                                        fdy / fdist

                                    bx =
                                        fcp.x + fnx * fMin

                                    by =
                                        fcp.y + fny * fMin

                                    rx =
                                        fcp.x - fl.x

                                    ry =
                                        fcp.y - fl.y

                                    fvx =
                                        -fl.omega * ry

                                    fvy =
                                        fl.omega * rx

                                    relVx =
                                        b.vx - fvx

                                    relVy =
                                        b.vy - fvy

                                    relVn =
                                        relVx * fnx + relVy * fny
                                in
                                if relVn < 0 then
                                    let
                                        isFast =
                                            abs fl.omega > 2

                                        boost =
                                            if isFast then
                                                1.18

                                            else
                                                0.82

                                        vx1 =
                                            b.vx - (1 + boost) * relVn * fnx

                                        vy1 =
                                            b.vy - (1 + boost) * relVn * fny
                                    in
                                    if isFast then
                                        let
                                            ( nextParts, nextSd ) =
                                                spawnParticles fcp.x fcp.y 7 True acc.seed acc.particles
                                        in
                                        { ball =
                                            { b
                                                | x = bx
                                                , y = by
                                                , vx = vx1 + fvx * 0.55
                                                , vy = vy1 + fvy * 0.55 - 125
                                            }
                                        , particles = nextParts
                                        , seed = nextSd
                                        , leds = pulseLed "ACT" m0.nowMs acc.leds
                                        }

                                    else
                                        { acc | ball = { b | x = bx, y = by, vx = vx1, vy = vy1 } }

                                else
                                    { acc | ball = { b | x = bx, y = by } }

                            else
                                acc
                        )
                        { ball = initialBall, particles = m0.particles, seed = m0.seed, leds = m0.leds }
                        m0.flippers
            in
            { outcome
                | model =
                    { m0
                        | ball = Just res.ball
                        , particles = res.particles
                        , seed = res.seed
                        , leds = res.leds
                    }
            }


collidePopBumpers : StepOutcome -> StepOutcome
collidePopBumpers outcome =
    let
        m =
            outcome.model
    in
    case m.ball of
        Nothing ->
            outcome

        Just b ->
            let
                scan rest acc =
                    case rest of
                        [] ->
                            outcome

                        pb :: tailBumpers ->
                            let
                                dx =
                                    b.x - pb.x

                                dy =
                                    b.y - pb.y

                                dist =
                                    hypot dx dy

                                minDist =
                                    b.r + pb.r
                            in
                            if dist < minDist && dist > 0.0001 then
                                let
                                    nx =
                                        dx / dist

                                    ny =
                                        dy / dist

                                    bx =
                                        pb.x + nx * minDist

                                    by =
                                        pb.y + ny * minDist

                                    speedOut =
                                        max 560 (hypot b.vx b.vy * 1.18)

                                    nextBall =
                                        { b | x = bx, y = by, vx = nx * speedOut, vy = ny * speedOut }

                                    ( nextParts, nextSeed ) =
                                        spawnParticles bx by 10 True m.seed m.particles

                                    nextBumpers =
                                        List.reverse acc ++ ({ pb | hitFlash = 1 } :: tailBumpers)

                                    updatedOutcome =
                                        { outcome
                                            | model =
                                                { m
                                                    | ball = Just nextBall
                                                    , popBumpers = nextBumpers
                                                    , particles = nextParts
                                                    , seed = nextSeed
                                                    , leds = pulseLed "ACT" m.nowMs m.leds
                                                }
                                        }

                                    afterPoints =
                                        awardPoints 25 pb.x (pb.y - pb.r) "BUMPER" Nothing updatedOutcome
                                in
                                { afterPoints | sfxEvents = afterPoints.sfxEvents ++ [ ( "bumper", afterPoints.model.combo ) ] }

                            else
                                scan tailBumpers (pb :: acc)
            in
            scan m.popBumpers []


collideMascot : StepOutcome -> StepOutcome
collideMascot outcome =
    let
        m =
            outcome.model
    in
    case ( m.ball, m.mascotBumper ) of
        ( Just b, Just mb ) ->
            let
                mdx =
                    b.x - mb.x

                mdy =
                    b.y - mb.y

                mdist =
                    hypot mdx mdy

                mMin =
                    b.r + mb.r
            in
            if mdist < mMin && mdist > 0.0001 then
                let
                    mnx =
                        mdx / mdist

                    mny =
                        mdy / mdist

                    bx =
                        mb.x + mnx * mMin

                    by =
                        mb.y + mny * mMin

                    speedOut =
                        max 580 (hypot b.vx b.vy * 1.2)

                    nextBall =
                        { b | x = bx, y = by, vx = mnx * speedOut, vy = mny * speedOut }

                    nextCombo =
                        if m.nowMs - m.lastHitMs < 1400 then
                            min 5 (m.combo + 1)

                        else
                            1

                    ( nextParts, nextSeed ) =
                        spawnParticles bx by 28 True m.seed m.particles

                    updatedOutcome =
                        { outcome
                            | model =
                                { m
                                    | ball = Just nextBall
                                    , mascotBumper = Just { mb | hitFlash = 1 }
                                    , particles = nextParts
                                    , seed = nextSeed
                                    , leds = pulseAllLeds m.nowMs m.leds
                                }
                            , hitMascot = True
                        }

                    afterPoints =
                        awardPoints
                            500
                            mb.x
                            (mb.y - mb.r)
                            "JACKPOT"
                            (Just ("JACKPOT +" ++ String.fromInt (500 * nextCombo)))
                            updatedOutcome
                in
                { afterPoints | sfxEvents = afterPoints.sfxEvents ++ [ ( "mascot", afterPoints.model.combo ) ] }

            else
                outcome

        _ ->
            outcome


collideTunnels : StepOutcome -> StepOutcome
collideTunnels outcome =
    let
        m =
            outcome.model
    in
    case m.ball of
        Nothing ->
            outcome

        Just b ->
            if not b.exitedLane || b.tunnelCooldown > 0 || m.ballState /= InPlay then
                outcome

            else
                let
                    scan idx rest =
                        case rest of
                            [] ->
                                outcome

                            tn :: tailTunnels ->
                                let
                                    dx =
                                        b.x - tn.x

                                    dy =
                                        b.y - tn.y

                                    dist =
                                        hypot dx dy
                                in
                                if dist < tn.r + b.r * 0.35 then
                                    let
                                        exitIdx =
                                            if idx == 0 then
                                                1

                                            else
                                                0

                                        nextCombo =
                                            if m.nowMs - m.lastHitMs < 1400 then
                                                min 5 (m.combo + 1)

                                            else
                                                1

                                        ( nextParts, nextSeed ) =
                                            spawnParticles tn.x tn.y 12 True m.seed m.particles

                                        pulsedTunnels =
                                            List.map (\t -> { t | pulse = 1 }) m.tunnels

                                        updatedOutcome =
                                            { outcome
                                                | model =
                                                    { m
                                                        | ballState = InTunnel { exitIdx = exitIdx, timer = 0.55 }
                                                        , tunnels = pulsedTunnels
                                                        , particles = nextParts
                                                        , seed = nextSeed
                                                        , leds = pulseLed "PORT" m.nowMs m.leds
                                                    }
                                            }

                                        afterPoints =
                                            awardPoints
                                                50
                                                tn.x
                                                (tn.y - tn.r)
                                                ("WARP " ++ tn.label)
                                                (Just ("WARP +" ++ String.fromInt (50 * nextCombo)))
                                                updatedOutcome
                                    in
                                    { afterPoints | sfxEvents = afterPoints.sfxEvents ++ [ ( "tunnel", afterPoints.model.combo ) ] }

                                else
                                    scan (idx + 1) tailTunnels
                in
                scan 0 m.tunnels


collideRollovers : StepOutcome -> StepOutcome
collideRollovers outcome =
    let
        m =
            outcome.model
    in
    if m.ballState /= InPlay then
        outcome

    else
        case m.ball of
            Nothing ->
                outcome

            Just b ->
                if not b.exitedLane then
                    outcome

                else
                    let
                        scan rest acc =
                            case rest of
                                [] ->
                                    outcome

                                rv :: tailRollovers ->
                                    if rv.cooldown > 0 then
                                        scan tailRollovers (rv :: acc)

                                    else
                                        let
                                            dist =
                                                hypot (b.x - rv.x) (b.y - rv.y)
                                        in
                                        if dist < b.r + rv.r then
                                            let
                                                hitRv =
                                                    { rv | cooldown = 0.45, pulse = 1.0, lit = True }

                                                nextRolloversRaw =
                                                    List.reverse acc ++ (hitRv :: tailRollovers)

                                                allLit =
                                                    not (List.isEmpty nextRolloversRaw)
                                                        && List.all .lit nextRolloversRaw

                                                finalRollovers =
                                                    if allLit then
                                                        List.map (\r -> { r | lit = False, pulse = 1.0 }) nextRolloversRaw

                                                    else
                                                        nextRolloversRaw

                                                lr =
                                                    m.lightRing

                                                nextMode =
                                                    if lr.mode == rv.mode then
                                                        nextBoardLightMode lr.mode

                                                    else
                                                        rv.mode

                                                nextRing =
                                                    { lr
                                                        | mode = nextMode
                                                        , waveTimer =
                                                            if allLit then
                                                                1.0

                                                            else
                                                                0.85
                                                    }

                                                ( nextParts, nextSeed ) =
                                                    spawnParticles rv.x rv.y 8 True m.seed m.particles

                                                baseOutcome =
                                                    { outcome
                                                        | model =
                                                            { m
                                                                | rollovers = finalRollovers
                                                                , lightRing = nextRing
                                                                , particles = nextParts
                                                                , seed = nextSeed
                                                                , leds = pulseLed "PORT" m.nowMs m.leds
                                                            }
                                                    }

                                                afterRolloverPts =
                                                    awardPoints 35 rv.x (rv.y - rv.r) ("LANE " ++ rv.label) Nothing baseOutcome

                                                withRolloverSfx =
                                                    { afterRolloverPts
                                                        | sfxEvents = afterRolloverPts.sfxEvents ++ [ ( "rollover", afterRolloverPts.model.combo ) ]
                                                    }
                                            in
                                            if allLit then
                                                let
                                                    mAfter =
                                                        withRolloverSfx.model

                                                    nextCombo2 =
                                                        if mAfter.nowMs - mAfter.lastHitMs < 1400 then
                                                            min 5 (mAfter.combo + 1)

                                                        else
                                                            1

                                                    afterBonus =
                                                        awardPoints
                                                            100
                                                            rv.x
                                                            (rv.y - rv.r - 14)
                                                            "RGB BONUS"
                                                            (Just ("RGB +" ++ String.fromInt (100 * nextCombo2)))
                                                            withRolloverSfx

                                                    withShiftSfx =
                                                        { afterBonus
                                                            | sfxEvents = afterBonus.sfxEvents ++ [ ( "lightshift", afterBonus.model.combo ) ]
                                                        }
                                                in
                                                advanceLightRing 2 withShiftSfx

                                            else
                                                withRolloverSfx

                                        else
                                            scan tailRollovers (rv :: acc)
                    in
                    scan m.rollovers []


collideSpinner : StepOutcome -> StepOutcome
collideSpinner outcome =
    let
        m =
            outcome.model
    in
    if m.ballState /= InPlay then
        outcome

    else
        case m.ball of
            Nothing ->
                outcome

            Just b ->
                let
                    sp =
                        m.spinner
                in
                if
                    not b.exitedLane
                        || sp.cooldown
                        > 0
                        || abs (b.x - sp.x)
                        >= sp.halfW
                        + b.r
                        || abs (b.y - sp.y)
                        >= b.r
                        + 7
                then
                    outcome

                else
                    let
                        speed =
                            hypot b.vx b.vy

                        nextSpinVel =
                            clampFloat 14 34 (speed * 0.045)

                        nextSpinner =
                            { sp
                                | cooldown = 0.35
                                , pulse = 1.0
                                , spinVel = nextSpinVel
                            }

                        lr =
                            m.lightRing

                        nextRing =
                            { lr
                                | mode = nextBoardLightMode lr.mode
                                , waveTimer = 1.0
                            }

                        nextCombo =
                            if m.nowMs - m.lastHitMs < 1400 then
                                min 5 (m.combo + 1)

                            else
                                1

                        ( nextParts, nextSeed ) =
                            spawnParticles sp.x sp.y 10 True m.seed m.particles

                        baseOutcome =
                            { outcome
                                | model =
                                    { m
                                        | spinner = nextSpinner
                                        , lightRing = nextRing
                                        , particles = nextParts
                                        , seed = nextSeed
                                        , leds = pulseLed "10G" m.nowMs m.leds
                                    }
                            }

                        afterPts =
                            awardPoints
                                40
                                sp.x
                                (sp.y - 14)
                                "PRISM"
                                (Just ("PRISM +" ++ String.fromInt (40 * nextCombo)))
                                baseOutcome

                        withSfx =
                            { afterPts
                                | sfxEvents =
                                    afterPts.sfxEvents
                                        ++ [ ( "spinner", afterPts.model.combo )
                                           , ( "lightshift", afterPts.model.combo )
                                           ]
                            }
                    in
                    advanceLightRing 1 withSfx


collideTargets : StepOutcome -> StepOutcome
collideTargets outcome =
    let
        m =
            outcome.model
    in
    if m.ballState /= InPlay then
        outcome

    else
        case m.ball of
            Nothing ->
                outcome

            Just b ->
                let
                    scan rest acc =
                        case rest of
                            [] ->
                                outcome

                            tg :: tailTargets ->
                                if tg.cooldown > 0 then
                                    scan tailTargets (tg :: acc)

                                else
                                    let
                                        cx =
                                            clampFloat tg.x (tg.x + tg.w) b.x

                                        cy =
                                            clampFloat tg.y (tg.y + tg.h) b.y

                                        tdx =
                                            b.x - cx

                                        tdy =
                                            b.y - cy

                                        tdistSq =
                                            tdx * tdx + tdy * tdy
                                    in
                                    if tdistSq < b.r * b.r then
                                        let
                                            hit =
                                                if tdistSq > 0.0001 then
                                                    let
                                                        tdist =
                                                            sqrt tdistSq

                                                        nx =
                                                            tdx / tdist

                                                        ny =
                                                            tdy / tdist
                                                    in
                                                    { nx = nx, ny = ny, bx = cx + nx * b.r, by = cy + ny * b.r }

                                                else
                                                    let
                                                        dl =
                                                            abs (b.x - tg.x)

                                                        dr =
                                                            abs (tg.x + tg.w - b.x)

                                                        dt2 =
                                                            abs (b.y - tg.y)

                                                        db =
                                                            abs (tg.y + tg.h - b.y)

                                                        mn =
                                                            min (min dl dr) (min dt2 db)
                                                    in
                                                    if mn == dt2 then
                                                        { nx = 0, ny = -1, bx = b.x, by = tg.y - b.r }

                                                    else if mn == db then
                                                        { nx = 0, ny = 1, bx = b.x, by = tg.y + tg.h + b.r }

                                                    else if mn == dl then
                                                        { nx = -1, ny = 0, bx = tg.x - b.r, by = b.y }

                                                    else
                                                        { nx = 1, ny = 0, bx = tg.x + tg.w + b.r, by = b.y }

                                            tvn =
                                                b.vx * hit.nx + b.vy * hit.ny

                                            ( vxFinal, vyFinal, seed1 ) =
                                                if tvn < 0 then
                                                    let
                                                        ( r1, s1 ) =
                                                            nextRand m.seed

                                                        vxA =
                                                            b.vx - 2.02 * tvn * hit.nx + (r1 - 0.5) * 75

                                                        vyA =
                                                            b.vy - 2.02 * tvn * hit.ny

                                                        curSpd =
                                                            hypot vxA vyA
                                                    in
                                                    if curSpd < 300 then
                                                        let
                                                            sc =
                                                                300 / max curSpd 1
                                                        in
                                                        ( vxA * sc, vyA * sc, s1 )

                                                    else
                                                        ( vxA, vyA, s1 )

                                                else
                                                    ( b.vx, b.vy, m.seed )

                                            wasLit =
                                                tg.lit

                                            hitTarget =
                                                { tg
                                                    | hitFlash = 1
                                                    , cooldown = 0.14
                                                    , lit = True
                                                    , hitCount = tg.hitCount + 1
                                                    , kick = 1.0
                                                }

                                            newTargets =
                                                List.reverse acc ++ (hitTarget :: tailTargets)

                                            ( nextParts, seed2 ) =
                                                spawnParticles cx cy 6 False seed1 m.particles

                                            lr =
                                                m.lightRing

                                            ( nextRing, shouldAdvanceRing ) =
                                                if not wasLit then
                                                    let
                                                        nextProg =
                                                            lr.wordProgress + 1
                                                    in
                                                    if nextProg >= 4 then
                                                        ( { lr | wordProgress = 0 }, True )

                                                    else
                                                        ( { lr | wordProgress = nextProg }, False )

                                                else
                                                    ( lr, False )

                                            basePts =
                                                if not wasLit then
                                                    15

                                                else
                                                    10

                                            nextOutcome =
                                                { outcome
                                                    | model =
                                                        { m
                                                            | ball = Just { b | x = hit.bx, y = hit.by, vx = vxFinal, vy = vyFinal }
                                                            , targets = newTargets
                                                            , lightRing = nextRing
                                                            , particles = nextParts
                                                            , seed = seed2
                                                            , leds = pulseLed "PORT" m.nowMs m.leds
                                                        }
                                                }

                                            afterPoints =
                                                awardPoints basePts cx cy tg.word Nothing nextOutcome

                                            withWordSfx =
                                                { afterPoints | sfxEvents = afterPoints.sfxEvents ++ [ ( "word", afterPoints.model.combo ) ] }
                                        in
                                        if shouldAdvanceRing then
                                            advanceLightRing 1 withWordSfx

                                        else
                                            withWordSfx

                                    else
                                        scan tailTargets (tg :: acc)
                in
                scan m.targets []


capSpeedAndCheckDrain : StepOutcome -> StepOutcome
capSpeedAndCheckDrain outcome =
    let
        m =
            outcome.model
    in
    if m.ballState /= InPlay then
        outcome

    else
        case m.ball of
            Nothing ->
                outcome

            Just b0 ->
                let
                    maxSpd =
                        if not b0.exitedLane then
                            1380

                        else
                            1240

                    spd =
                        hypot b0.vx b0.vy

                    b1 =
                        if spd > maxSpd then
                            let
                                cap =
                                    maxSpd / spd
                            in
                            { b0 | vx = b0.vx * cap, vy = b0.vy * cap }

                        else
                            b0
                in
                -- Safety net: if ball somehow falls back down the plunger lane, catch it on the plunger
                if not b1.exitedLane && b1.vy > 0 && b1.y >= plungerRestY m.playfield then
                    { outcome | model = loadBallOnPlunger m }

                else if b1.y - b1.r > m.playfield.tableBottom + 18 then
                    let
                        nextBalls =
                            m.balls - 1
                    in
                    if nextBalls <= 0 then
                        { outcome
                            | model =
                                { m
                                    | ball = Nothing
                                    , balls = 0
                                    , combo = 1
                                }
                            , gameOver = True
                            , sfxEvents = outcome.sfxEvents ++ [ ( "drain", 1 ) ]
                        }

                    else
                        { outcome
                            | model =
                                { m
                                    | ball = Nothing
                                    , balls = nextBalls
                                    , combo = 1
                                    , relaunchTimer = 0.5
                                }
                            , sfxEvents = outcome.sfxEvents ++ [ ( "drain", 1 ) ]
                        }

                else
                    { outcome | model = { m | ball = Just b1 } }


updateBallTrailAndStuck : Float -> StepOutcome -> StepOutcome
updateBallTrailAndStuck dt outcome =
    let
        m =
            outcome.model
    in
    if m.ballState /= InPlay then
        outcome

    else
        case m.ball of
            Nothing ->
                outcome

            Just b0 ->
                let
                    nextTrail =
                        (b0.trail ++ [ { x = b0.x, y = b0.y } ])
                            |> (\tr ->
                                    if List.length tr > 10 then
                                        List.drop (List.length tr - 10) tr

                                    else
                                        tr
                               )

                    bWithTrail =
                        { b0 | trail = nextTrail }
                in
                if hypot b0.vx b0.vy < 42 then
                    let
                        nextStuck =
                            m.stuckTimer + dt
                    in
                    if nextStuck > 0.55 then
                        let
                            ( r1, s1 ) =
                                nextRand m.seed

                            kickDir =
                                if r1 > 0.5 then
                                    1

                                else
                                    -1
                        in
                        { outcome
                            | model =
                                { m
                                    | ball = Just { bWithTrail | vx = b0.vx + kickDir * 190, vy = b0.vy - 220 }
                                    , stuckTimer = 0
                                    , seed = s1
                                }
                        }

                    else
                        { outcome | model = { m | ball = Just bWithTrail, stuckTimer = nextStuck } }

                else
                    { outcome | model = { m | ball = Just bWithTrail, stuckTimer = 0 } }
