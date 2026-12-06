module Pinball.Physics exposing
    ( StepOutcome
    , buildGeometry
    , computePlayfield
    , launchBall
    , segmentClosestPoint
    , solveElbow
    , spawnParticles
    , stepPhysics
    )

import Pinball.Rack exposing (pulseAllLeds, pulseLed)
import Pinball.Types
    exposing
        ( Ball
        , Flipper
        , Floater
        , MascotBumper
        , Mode(..)
        , Model
        , Particle
        , Playfield
        , Point
        , Rail
        , Side(..)
        , Target
        , clampFloat
        , easeOutCubic
        , lerp
        , nextRand
        , shrinkScale
        )


type alias StepOutcome =
    { model : Model
    , hitMascot : Bool
    , gameOver : Bool
    , triggeredNudge : Bool
    , newHighScore : Maybe Int
    }


hypot : Float -> Float -> Float
hypot dx dy =
    sqrt (dx * dx + dy * dy)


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
                clampFloat 540 (min 680 (w - 420)) (shrunkTermW + 52)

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


buildGeometry : Playfield -> Bool -> Float -> List Flipper -> ( List Flipper, List Rail )
buildGeometry pf isDesktop deploy prevFlippers =
    let
        w =
            pf.width

        tl =
            pf.tableLeft

        tr =
            pf.tableRight

        tt =
            pf.tableTop

        tb =
            pf.tableBottom

        centerX =
            (tl + tr) / 2

        tableW =
            tr - tl

        eased =
            easeOutCubic deploy

        cfg =
            if isDesktop then
                let
                    fLen =
                        clampFloat 102 128 (tableW * 0.21)

                    dGap =
                        toFloat (round (fLen + 26))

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
                        clampFloat 72 118 (tableW * 0.34)

                    dGap =
                        toFloat (round (fLen + 20))

                    pLen =
                        clampFloat 58 84 (tableW * 0.24)
                in
                { flipperLen = fLen
                , drainHalfGap = dGap
                , deployedY = tb - 38
                , parkedLen = pLen
                , parkedY = tb - 76
                , parkedLeftX = -pLen + 26
                , parkedRightX = w + pLen - 26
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
                7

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

        rails =
            [ { ax = tl, ay = cfg.deployedY - chuteDrop, bx = deployedLeftX - 3, by = cfg.deployedY - 2, isSlingshot = False }
            , { ax = tr, ay = cfg.deployedY - chuteDrop, bx = deployedRightX + 3, by = cfg.deployedY - 2, isSlingshot = False }
            , { ax = tl, ay = tt + corner, bx = tl + corner, by = tt, isSlingshot = False }
            , { ax = tr - corner, ay = tt, bx = tr, by = tt + corner, isSlingshot = False }
            , { ax = tl, ay = cfg.deployedY - 190, bx = tl + 14, by = cfg.deployedY - 156, isSlingshot = True }
            , { ax = tl + 14, ay = cfg.deployedY - 156, bx = tl, by = cfg.deployedY - 122, isSlingshot = True }
            , { ax = tr, ay = cfg.deployedY - 190, bx = tr - 14, by = cfg.deployedY - 156, isSlingshot = True }
            , { ax = tr - 14, ay = cfg.deployedY - 156, bx = tr, by = cfg.deployedY - 122, isSlingshot = True }
            ]
    in
    ( [ leftFlipper, rightFlipper ], rails )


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


launchBall : Model -> Model
launchBall model =
    let
        pf =
            model.playfield

        launchFromRight =
            modBy 2 model.balls == 1

        x =
            if launchFromRight then
                pf.tableRight - 22

            else
                pf.tableLeft + 22

        y =
            pf.tableBottom - 140

        ( r1, s1 ) =
            nextRand model.seed

        ( r2, s2 ) =
            nextRand s1

        vx =
            if launchFromRight then
                -(190 + r1 * 110)

            else
                190 + r1 * 110

        vy =
            -(760 + r2 * 140)

        ( nextParticles, s3 ) =
            spawnParticles x y 10 True s2 model.particles

        newBall =
            { x = x
            , y = y
            , vx = vx
            , vy = vy
            , r = 8.5
            , trail = []
            }
    in
    { model
        | ball = Just newBall
        , stuckTimer = 0
        , seed = s3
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

        model1 =
            { model0
                | deploy = nextDeploy
                , flippers = deployedFlippers
                , playSeconds = nextPlaySeconds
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
            }

        sdt =
            dt / 4

        afterSubsteps =
            initOutcome
                |> runSubstep sdt
                |> runSubstep sdt
                |> runSubstep sdt
                |> runSubstep sdt

        afterTrailAndStuck =
            updateBallTrailAndStuck dt afterSubsteps

        mFinal =
            afterTrailAndStuck.model

        decayedTargets =
            List.map
                (\tg ->
                    { tg
                        | hitFlash = max 0 (tg.hitFlash - dt * 2.6)
                        , cooldown = max 0 (tg.cooldown - dt)
                    }
                )
                mFinal.targets

        decayedMascot =
            Maybe.map
                (\mb -> { mb | hitFlash = max 0 (mb.hitFlash - dt * 2.5) })
                mFinal.mascotBumper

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
                | targets = decayedTargets
                , mascotBumper = decayedMascot
                , particles = decayedParticles
                , floaters = decayedFloaters
            }
    }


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
        case m1.ball of
            Nothing ->
                if m1.relaunchTimer > 0 then
                    let
                        nextTimer =
                            m1.relaunchTimer - sdt
                    in
                    if nextTimer <= 0 && m1.balls > 0 then
                        { outcome | model = launchBall { m1 | relaunchTimer = 0 } }

                    else
                        { outcome | model = { m1 | relaunchTimer = nextTimer } }

                else
                    { outcome | model = m1 }

            Just b0 ->
                let
                    vy1 =
                        (b0.vy + 760 * sdt) * (0.998 ^ (sdt * 60))

                    vx1 =
                        b0.vx * (0.996 ^ (sdt * 60))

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
                    |> collideMascot
                    |> collideTargets
                    |> capSpeedAndCheckDrain


collideWalls : StepOutcome -> StepOutcome
collideWalls outcome =
    let
        m =
            outcome.model

        pf =
            m.playfield
    in
    case m.ball of
        Nothing ->
            outcome

        Just b0 ->
            let
                ( b1, leds1 ) =
                    if b0.x - b0.r < pf.tableLeft then
                        ( { b0 | x = pf.tableLeft + b0.r, vx = abs b0.vx * 0.88 }
                        , pulseLed "PORT" m.nowMs m.leds
                        )

                    else if b0.x + b0.r > pf.tableRight then
                        ( { b0 | x = pf.tableRight - b0.r, vx = -(abs b0.vx) * 0.88 }
                        , pulseLed "PORT" m.nowMs m.leds
                        )

                    else
                        ( b0, m.leds )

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
                                        }

                                    else
                                        { acc | ball = bNext }

                                else
                                    { acc | ball = { b | x = bx, y = by } }

                            else
                                acc
                        )
                        { ball = initialBall, particles = m0.particles, seed = m0.seed, leds = m0.leds }
                        m0.rails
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
                        max 540 (hypot b.vx b.vy * 1.15)

                    nextBall =
                        { b | x = bx, y = by, vx = mnx * speedOut, vy = mny * speedOut }

                    nextCombo =
                        if m.nowMs - m.lastHitMs < 1400 then
                            min 5 (m.combo + 1)

                        else
                            1

                    ( nextParts, nextSeed ) =
                        spawnParticles bx by 16 True m.seed m.particles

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
                in
                awardPoints
                    100
                    mb.x
                    (mb.y - mb.r)
                    "MASCOT"
                    (Just ("MASCOT +" ++ String.fromInt (100 * nextCombo)))
                    updatedOutcome

            else
                outcome

        _ ->
            outcome


collideTargets : StepOutcome -> StepOutcome
collideTargets outcome =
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

                                        hitTarget =
                                            { tg | hitFlash = 1, cooldown = 0.14 }

                                        newTargets =
                                            List.reverse acc ++ (hitTarget :: tailTargets)

                                        ( nextParts, seed2 ) =
                                            spawnParticles cx cy 6 False seed1 m.particles

                                        nextOutcome =
                                            { outcome
                                                | model =
                                                    { m
                                                        | ball = Just { b | x = hit.bx, y = hit.by, vx = vxFinal, vy = vyFinal }
                                                        , targets = newTargets
                                                        , particles = nextParts
                                                        , seed = seed2
                                                        , leds = pulseLed "PORT" m.nowMs m.leds
                                                    }
                                            }
                                    in
                                    awardPoints 10 cx cy tg.word Nothing nextOutcome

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
    case m.ball of
        Nothing ->
            outcome

        Just b0 ->
            let
                spd =
                    hypot b0.vx b0.vy

                b1 =
                    if spd > 1160 then
                        let
                            cap =
                                1160 / spd
                        in
                        { b0 | vx = b0.vx * cap, vy = b0.vy * cap }

                    else
                        b0
            in
            if b1.y - b1.r > m.playfield.tableBottom + 18 then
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
                    }

                else
                    { outcome
                        | model =
                            { m
                                | ball = Nothing
                                , balls = nextBalls
                                , combo = 1
                                , relaunchTimer = 0.65
                            }
                    }

            else
                { outcome | model = { m | ball = Just b1 } }


updateBallTrailAndStuck : Float -> StepOutcome -> StepOutcome
updateBallTrailAndStuck dt outcome =
    let
        m =
            outcome.model
    in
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
