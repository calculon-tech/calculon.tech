module Pinball exposing
    ( Model
    , Msg
    , PinballFlags
    , init
    , isActive
    , startGame
    , subscriptions
    , update
    , view
    )

import Browser.Events
import Html exposing (Html)
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Pinball.Leaderboard
    exposing
        ( fetchLeaderboardCmd
        , handleGotLeaderboard
        , handleGotPasskeyResult
        , handleGotSubmitScore
        , handleGotTurnstileToken
        , scoresApiUrl
        , startPasskeyLogin
        , startPasskeyLogout
        , startPasskeyRegister
        , submitScore
        )
import Pinball.Physics
    exposing
        ( buildGeometry
        , buildMascotGuards
        , computePlayfield
        , firePlunger
        , loadBallOnPlunger
        , plungerDividerX
        , rotateRollovers
        , stepPhysics
        )
import Pinball.Presence
    exposing
        ( fetchLivePlayers
        , presenceApiUrl
        , presenceStreamUrl
        , sendPresence
        )
import Pinball.Rack exposing (initLeds, pulseAllLeds, pulseLed, stepLeds)
import Pinball.Types
    exposing
        ( Ball
        , BallState(..)
        , BoardLightMode(..)
        , Mode(..)
        , Msg(..)
        , SavedGame
        , Side(..)
        , boardLightModeName
        , clampFloat
        , decodeScanPayload
        , encodeSavedGame
        , highScoreKey
        , minDesktopWidth
        , nextRand
        , submitOptKey
        )
import Pinball.View
import Ports
    exposing
        ( pinballLivePlayers
        , pinballPasskeyResult
        , pinballTargetsScanned
        , pinballTurnstileToken
        , sendBlurCmd
        , sendIntent
        , sendPinballAudioStateCmd
        , sendPinballClearSaveCmd
        , sendPinballDomStateCmd
        , sendPinballNudgeCookieCmd
        , sendPinballPresenceStreamCmd
        , sendPinballSaveGameCmd
        , sendPinballScanCmd
        , sendPinballSoundCmd
        , sendPinballStorageCmd
        , sendPinballWinkMascotCmd
        )
import Set
import Task
import Time


type alias Model =
    Pinball.Types.Model


type alias Msg =
    Pinball.Types.Msg


type alias PinballFlags =
    Pinball.Types.PinballFlags


isActive : Model -> Bool
isActive model =
    model.mode /= Idle


init : Bool -> String -> PinballFlags -> ( Model, Cmd Msg )
init reducedMotion siteOrigin flags =
    let
        w =
            flags.width

        h =
            flags.height

        isDesktop =
            w >= minDesktopWidth

        enabled =
            w >= 300

        pf =
            computePlayfield w h isDesktop False

        geom =
            buildGeometry pf isDesktop 0 [] [] Nothing Nothing

        apiUrl =
            scoresApiUrl siteOrigin

        presUrl =
            presenceApiUrl siteOrigin

        cleanUser =
            String.left 12 flags.username

        model : Model
        model =
            { enabled = enabled
            , isDesktop = isDesktop
            , reducedMotion = reducedMotion
            , scoresUrl = apiUrl
            , presenceUrl = presUrl
            , mode = Idle
            , soundEnabled = False
            , promptSide = LeftSide
            , savedGame = flags.savedGame
            , livePlayers = 0
            , sessionId = flags.sessionId
            , tick = 0
            , nowMs = 0
            , clockPosix = Time.millisToPosix 0
            , timeZone = Time.utc
            , seed = 133742
            , deploy = 0
            , deployTarget = 0
            , playfield = pf
            , flippers = geom.flippers
            , rails = geom.rails
            , mascotGuards = []
            , tunnels = geom.tunnels
            , popBumpers = geom.popBumpers
            , rollovers = geom.rollovers
            , spinner = geom.spinner
            , lightRing = geom.lightRing
            , targets = []
            , mascotBumper = Nothing
            , ball = Nothing
            , ballState = OnPlunger
            , plungerCharge = 0
            , plungerHeld = False
            , particles = []
            , floaters = []
            , leds = initLeds
            , leftPressed = False
            , rightPressed = False
            , leftPointers = Set.empty
            , rightPointers = Set.empty
            , score = 0
            , highScore = max 0 flags.highScore
            , balls = 3
            , combo = 1
            , hits = 0
            , hitLog = []
            , lastHitMs = -10000
            , playSeconds = 0
            , relaunchTimer = 0
            , stuckTimer = 0
            , launchDelay = 0
            , nudged = flags.nudged
            , showNudge = False
            , username = cleanUser
            , usernameInput = cleanUser
            , submitOptIn = flags.submitOptIn
            , submitting = False
            , boardLoaded = False
            , globalBoard = []
            , globalTotal = 0
            , globalYou = Nothing
            , boardStatus = Nothing
            , turnstileSiteKey = Nothing
            , pendingScoreSubmit = Nothing
            , passkeySupported = flags.passkeySupported
            , passkeyUser = Nothing
            , passkeyBusy = False
            , editingUsername = String.isEmpty cleanUser
            }
    in
    ( model
    , Cmd.batch
        [ Task.perform GotTimeZone Time.here
        , Task.perform GotInitialTime Time.now
        , fetchLeaderboardCmd apiUrl cleanUser
        , fetchLivePlayers presUrl
        , if enabled then
            sendPinballPresenceStreamCmd (presenceStreamUrl siteOrigin) presUrl flags.sessionId

          else
            Cmd.none
        ]
    )


recomputeLayout : Float -> Float -> Model -> Model
recomputeLayout w h model =
    let
        isDesktop =
            w >= minDesktopWidth

        enabled =
            w >= 300

        playing =
            model.mode == Playing

        pf =
            computePlayfield w h isDesktop playing

        geom =
            buildGeometry
                pf
                isDesktop
                model.deploy
                model.flippers
                model.rollovers
                (Just model.spinner)
                (Just model.lightRing)
    in
    { model
        | enabled = enabled
        , isDesktop = isDesktop
        , playfield = pf
        , flippers = geom.flippers
        , rails = geom.rails
        , tunnels = geom.tunnels
        , popBumpers = geom.popBumpers
        , rollovers = geom.rollovers
        , spinner = geom.spinner
        , lightRing = geom.lightRing
    }


sendPinballBallPosCmd : Bool -> Float -> Float -> Cmd msg
sendPinballBallPosCmd active x y =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "pinballBallPos" )
            , ( "active", Encode.bool active )
            , ( "x", Encode.float x )
            , ( "y", Encode.float y )
            ]
        )


sendPinballBoardLightCmd : BoardLightMode -> Bool -> Cmd msg
sendPinballBoardLightCmd lightMode isShow =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "pinballBoardLight" )
            , ( "mode", Encode.string (boardLightModeName lightMode) )
            , ( "show", Encode.bool isShow )
            ]
        )


ballPosCmd : Model -> Cmd Msg
ballPosCmd model =
    if model.mode /= Playing then
        Cmd.none

    else
        case model.ball of
            Nothing ->
                sendPinballBallPosCmd False 0 0

            Just ball ->
                case model.ballState of
                    InTunnel info ->
                        case model.tunnels of
                            t0 :: t1 :: _ ->
                                let
                                    ( entryT, exitT ) =
                                        if info.exitIdx == 0 then
                                            ( t1, t0 )

                                        else
                                            ( t0, t1 )

                                    t =
                                        clampFloat 0 1 (1 - info.timer / 0.55)

                                    u =
                                        1 - t

                                    midX =
                                        (t0.x + t1.x) / 2

                                    midY =
                                        max t0.y t1.y + 28

                                    bx =
                                        u * u * entryT.x + 2 * u * t * midX + t * t * exitT.x

                                    by =
                                        u * u * entryT.y + 2 * u * t * midY + t * t * exitT.y
                                in
                                sendPinballBallPosCmd True bx by

                            _ ->
                                sendPinballBallPosCmd True ball.x ball.y

                    _ ->
                        sendPinballBallPosCmd True ball.x ball.y


scanCmdFor : Model -> Cmd Msg
scanCmdFor model =
    let
        pf =
            model.playfield

        maxY =
            pf.tableBottom
                - (if model.isDesktop then
                    175

                   else
                    140
                  )
    in
    sendPinballScanCmd
        { tableLeft = pf.tableLeft
        , tableRight = plungerDividerX pf - 2
        , tableTop = pf.tableTop
        , tableBottom = pf.tableBottom
        , maxY = maxY
        }


sfxCmd : Bool -> String -> Int -> Cmd Msg
sfxCmd soundEnabled kind combo =
    if soundEnabled then
        sendPinballSoundCmd kind combo

    else
        Cmd.none


flipperSoundCmd : Model -> Bool -> Cmd Msg
flipperSoundCmd model wasPressed =
    if model.mode == Playing && not wasPressed then
        sfxCmd model.soundEnabled "flipper" 1

    else
        Cmd.none


releasePlunger : Model -> ( Model, Cmd Msg )
releasePlunger model =
    if model.mode == Playing && model.ballState == OnPlunger && model.plungerHeld then
        ( firePlunger model
        , sfxCmd model.soundEnabled "launch" 1
        )

    else
        ( { model | plungerHeld = False }, Cmd.none )


serializeSavedGame : Model -> SavedGame
serializeSavedGame model =
    let
        pf =
            model.playfield

        tableW =
            max 1 (pf.tableRight - pf.tableLeft)

        tableH =
            max 1 (pf.tableBottom - pf.tableTop)

        ballStateKind =
            case model.ballState of
                OnPlunger ->
                    "OnPlunger"

                InPlay ->
                    "InPlay"

                InTunnel _ ->
                    "InTunnel"

        ballCoords =
            case model.ball of
                Just b ->
                    { rx = clampFloat 0 1 ((b.x - pf.tableLeft) / tableW)
                    , ry = clampFloat 0 1 ((b.y - pf.tableTop) / tableH)
                    , vx = b.vx
                    , vy = b.vy
                    }

                Nothing ->
                    { rx = 0.5, ry = 0.5, vx = 0, vy = 0 }
    in
    { score = model.score
    , balls = max 1 model.balls
    , combo = max 1 model.combo
    , hits = max 0 model.hits
    , playSeconds = max 0 model.playSeconds
    , ballStateKind = ballStateKind
    , rx = ballCoords.rx
    , ry = ballCoords.ry
    , vx = ballCoords.vx
    , vy = ballCoords.vy
    , hitLog = List.take 10 model.hitLog
    }


startGame : Model -> ( Model, Cmd Msg )
startGame model =
    if not model.enabled then
        ( model, Cmd.none )

    else
        let
            delay =
                if model.reducedMotion then
                    0.02

                else
                    0.38

            resetRollovers =
                List.map (\rv -> { rv | lit = False, pulse = 0, cooldown = 0 }) model.rollovers

            sp0 =
                model.spinner

            resetSpinner =
                { sp0 | spinVel = 0, spinAccum = 0, pulse = 0, cooldown = 0 }

            lr0 =
                model.lightRing

            resetLightRing =
                { lr0
                    | litCount = 0
                    , rank = 1
                    , mode = LightAmber
                    , waveTimer = 0
                    , showTimer = 0
                    , wordProgress = 0
                }

            started =
                { model
                    | mode = Playing
                    , savedGame = Nothing
                    , livePlayers = max 1 model.livePlayers
                    , deployTarget = 1
                    , score = 0
                    , balls = 3
                    , combo = 1
                    , hits = 0
                    , hitLog = []
                    , lastHitMs = -10000
                    , playSeconds = 0
                    , particles = []
                    , floaters = []
                    , rollovers = resetRollovers
                    , spinner = resetSpinner
                    , lightRing = resetLightRing
                    , leftPressed = False
                    , rightPressed = False
                    , leftPointers = Set.empty
                    , rightPointers = Set.empty
                    , relaunchTimer = 0
                    , stuckTimer = 0
                    , launchDelay = delay
                    , leds = pulseAllLeds model.nowMs model.leds
                }
                    |> recomputeLayout model.playfield.width model.playfield.height
                    |> loadBallOnPlunger
        in
        ( started
        , Cmd.batch
            [ sendPinballClearSaveCmd
            , sendPinballDomStateCmd True True
            , sendPinballBoardLightCmd started.lightRing.mode False
            , sendPinballAudioStateCmd model.soundEnabled True
            , sfxCmd model.soundEnabled "start" 1
            , sendBlurCmd
            , sendPresence model.presenceUrl model.sessionId True
            ]
        )


pauseGame : Model -> ( Model, Cmd Msg )
pauseGame model =
    if model.mode /= Playing then
        ( model, Cmd.none )

    else
        let
            saved =
                serializeSavedGame model

            paused =
                { model
                    | mode = Paused
                    , savedGame = Just saved
                    , deployTarget = 0
                    , leftPressed = False
                    , rightPressed = False
                    , leftPointers = Set.empty
                    , rightPointers = Set.empty
                    , plungerHeld = False
                    , launchDelay = 0
                }
                    |> recomputeLayout model.playfield.width model.playfield.height
        in
        ( paused
        , Cmd.batch
            [ sendPinballDomStateCmd True False
            , sendPinballBallPosCmd False 0 0
            , sendPinballAudioStateCmd model.soundEnabled False
            , sendPinballSaveGameCmd (encodeSavedGame saved)
            , sendPresence model.presenceUrl model.sessionId False
            ]
        )


resumeGame : Model -> ( Model, Cmd Msg )
resumeGame model =
    if not model.enabled then
        ( model, Cmd.none )

    else
        case model.savedGame of
            Nothing ->
                startGame model

            Just saved ->
                let
                    delay =
                        if model.reducedMotion then
                            0.02

                        else
                            0.38

                    baseResumed =
                        { model
                            | mode = Playing
                            , livePlayers = max 1 model.livePlayers
                            , deployTarget = 1
                            , score = max 0 saved.score
                            , balls = max 1 saved.balls
                            , combo = max 1 saved.combo
                            , hits = max 0 saved.hits
                            , playSeconds = max 0 saved.playSeconds
                            , hitLog = saved.hitLog
                            , lastHitMs = -10000
                            , particles = []
                            , floaters = []
                            , leftPressed = False
                            , rightPressed = False
                            , leftPointers = Set.empty
                            , rightPointers = Set.empty
                            , plungerCharge = 0
                            , plungerHeld = False
                            , relaunchTimer = 0
                            , stuckTimer = 0
                            , launchDelay = delay
                            , leds = pulseAllLeds model.nowMs model.leds
                        }
                            |> recomputeLayout model.playfield.width model.playfield.height

                    resumed =
                        if saved.ballStateKind == "InPlay" then
                            let
                                pf =
                                    baseResumed.playfield

                                tableW =
                                    max 1 (pf.tableRight - pf.tableLeft)

                                tableH =
                                    max 1 (pf.tableBottom - pf.tableTop)

                                r =
                                    8.5

                                bx =
                                    clampFloat (pf.tableLeft + r + 2) (pf.tableRight - r - 2) (pf.tableLeft + clampFloat 0 1 saved.rx * tableW)

                                by =
                                    clampFloat (pf.tableTop + r + 2) (pf.tableBottom - 120) (pf.tableTop + clampFloat 0 1 saved.ry * tableH)

                                restoredBall : Ball
                                restoredBall =
                                    { x = bx
                                    , y = by
                                    , vx = clampFloat -1400 1400 saved.vx
                                    , vy = clampFloat -1400 1400 saved.vy
                                    , r = r
                                    , trail = []
                                    , exitedLane = bx < plungerDividerX pf - r
                                    , tunnelCooldown = 0
                                    }
                            in
                            { baseResumed
                                | ball = Just restoredBall
                                , ballState = InPlay
                            }

                        else
                            loadBallOnPlunger baseResumed
                in
                ( resumed
                , Cmd.batch
                    [ sendPinballDomStateCmd True True
                    , sendPinballBoardLightCmd resumed.lightRing.mode (resumed.lightRing.showTimer > 0)
                    , sendPinballAudioStateCmd model.soundEnabled True
                    , sfxCmd model.soundEnabled "start" 1
                    , sendBlurCmd
                    , sendPresence model.presenceUrl model.sessionId True
                    ]
                )


exitGame : Model -> ( Model, Cmd Msg )
exitGame model =
    let
        exited =
            { model
                | mode = Idle
                , deployTarget = 0
                , launchDelay = 0
                , ball = Nothing
                , ballState = OnPlunger
                , plungerCharge = 0
                , plungerHeld = False
                , leftPressed = False
                , rightPressed = False
                , leftPointers = Set.empty
                , rightPointers = Set.empty
                , particles = []
                , floaters = []
                , targets = []
                , mascotBumper = Nothing
                , mascotGuards = []
            }
                |> recomputeLayout model.playfield.width model.playfield.height
    in
    ( exited
    , Cmd.batch
        [ sendPinballDomStateCmd False False
        , sendPinballBallPosCmd False 0 0
        , sendPinballAudioStateCmd model.soundEnabled False
        , sendPresence model.presenceUrl model.sessionId False
        ]
    )


showGameOver : Model -> ( Model, Cmd Msg )
showGameOver model =
    let
        ( nextHigh, highSaveCmd ) =
            if model.score > model.highScore then
                ( model.score
                , sendPinballStorageCmd highScoreKey (String.fromInt model.score)
                )

            else
                ( model.highScore, Cmd.none )

        baseModel =
            { model
                | mode = GameOver
                , savedGame = Nothing
                , promptSide = LeftSide
                , deployTarget = 0
                , leftPressed = False
                , rightPressed = False
                , leftPointers = Set.empty
                , rightPointers = Set.empty
                , ball = Nothing
                , ballState = OnPlunger
                , plungerCharge = 0
                , plungerHeld = False
                , launchDelay = 0
                , highScore = nextHigh
            }
                |> recomputeLayout model.playfield.width model.playfield.height

        ( finalModel, submitCmd ) =
            if baseModel.submitOptIn && not (String.isEmpty baseModel.username) && baseModel.highScore > 0 then
                submitScore False baseModel

            else
                ( baseModel, Cmd.none )
    in
    ( finalModel
    , Cmd.batch
        [ highSaveCmd
        , sendPinballClearSaveCmd
        , sendPinballDomStateCmd True False
        , sendPinballBallPosCmd False 0 0
        , sendPinballAudioStateCmd model.soundEnabled False
        , sfxCmd model.soundEnabled "gameover" 1
        , sendPresence model.presenceUrl model.sessionId False
        , submitCmd
        ]
    )


nudgeOrLaunch : Model -> Model
nudgeOrLaunch model =
    if model.mode /= Playing || model.ballState /= InPlay then
        model

    else
        case model.ball of
            Nothing ->
                model

            Just b ->
                let
                    ( r, nextSeed ) =
                        nextRand model.seed
                in
                { model
                    | ball = Just { b | vy = b.vy - 140, vx = b.vx + (r - 0.5) * 140 }
                    , seed = nextSeed
                    , leds = pulseLed "10G" model.nowMs model.leds
                }


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        NoOp ->
            ( model, Cmd.none )

        GotTimeZone zone ->
            ( { model | timeZone = zone }, Cmd.none )

        GotInitialTime posix ->
            let
                ms =
                    Time.posixToMillis posix
            in
            ( { model
                | clockPosix = posix
                , seed = max 1 (modBy 2147483647 (abs ms + 133742))
              }
            , Cmd.none
            )

        Resized wInt hInt ->
            let
                w =
                    toFloat wInt

                h =
                    toFloat hInt

                resized =
                    recomputeLayout w h model
            in
            if not resized.enabled && resized.mode /= Idle then
                exitGame resized

            else if resized.mode == Playing then
                ( resized, scanCmdFor resized )

            else
                ( resized, Cmd.none )

        SysTick posix ->
            if not model.enabled || (model.reducedMotion && model.mode /= Playing) then
                ( model, Cmd.none )

            else
                ( { model | tick = model.tick + 1, clockPosix = posix }
                , Cmd.none
                )

        LedTick _ ->
            if not model.enabled then
                ( model, Cmd.none )

            else
                let
                    nextNow =
                        model.nowMs + 220

                    reduced =
                        model.reducedMotion && model.mode /= Playing

                    ( nextLeds, nextSeed ) =
                        stepLeds reduced nextNow model.seed model.leds
                in
                ( { model | nowMs = nextNow, leds = nextLeds, seed = nextSeed }
                , Cmd.none
                )

        Frame deltaMs ->
            if not model.enabled then
                ( model, Cmd.none )

            else
                let
                    dt =
                        clampFloat 0.001 0.033 (deltaMs / 1000)

                    nextNow =
                        model.nowMs + deltaMs

                    reduced =
                        model.reducedMotion && model.mode /= Playing

                    ( steppedLeds, seedAfterLeds ) =
                        stepLeds reduced nextNow model.seed model.leds

                    m0 =
                        { model | nowMs = nextNow, leds = steppedLeds, seed = seedAfterLeds }

                    ( m1, launchScanCmd ) =
                        if m0.mode == Playing && m0.launchDelay > 0 then
                            let
                                rem =
                                    m0.launchDelay - dt
                            in
                            if rem <= 0 then
                                ( { m0 | launchDelay = 0 }
                                , scanCmdFor m0
                                )

                            else
                                ( { m0 | launchDelay = rem }, Cmd.none )

                        else
                            ( m0, Cmd.none )

                    outcome =
                        stepPhysics dt m1

                    highCmd =
                        case outcome.newHighScore of
                            Just hs ->
                                sendPinballStorageCmd highScoreKey (String.fromInt hs)

                            Nothing ->
                                Cmd.none

                    winkCmd =
                        if outcome.hitMascot then
                            sendPinballWinkMascotCmd

                        else
                            Cmd.none

                    nudgeCmd =
                        if outcome.triggeredNudge then
                            sendPinballNudgeCookieCmd

                        else
                            Cmd.none

                    sfxCmds =
                        if model.soundEnabled then
                            List.map (\( sfx, combo ) -> sendPinballSoundCmd sfx combo) outcome.sfxEvents

                        else
                            []

                    lightChanged =
                        m1.lightRing.mode
                            /= outcome.model.lightRing.mode
                            || (m1.lightRing.showTimer > 0)
                            /= (outcome.model.lightRing.showTimer > 0)

                    boardLightCmd =
                        if lightChanged then
                            sendPinballBoardLightCmd
                                outcome.model.lightRing.mode
                                (outcome.model.lightRing.showTimer > 0)

                        else
                            Cmd.none

                    posCmd =
                        ballPosCmd outcome.model
                in
                if outcome.gameOver then
                    let
                        ( overModel, overCmd ) =
                            showGameOver outcome.model
                    in
                    ( overModel
                    , Cmd.batch (launchScanCmd :: highCmd :: winkCmd :: nudgeCmd :: boardLightCmd :: overCmd :: sfxCmds)
                    )

                else
                    ( outcome.model
                    , Cmd.batch (launchScanCmd :: highCmd :: winkCmd :: nudgeCmd :: boardLightCmd :: posCmd :: sfxCmds)
                    )

        TargetsScanned val ->
            case Decode.decodeValue decodeScanPayload val of
                Ok payload ->
                    ( { model
                        | targets = payload.targets
                        , mascotBumper = payload.mascotBumper
                        , mascotGuards = buildMascotGuards payload.mascotBumper
                      }
                    , Cmd.none
                    )

                Err _ ->
                    ( model, Cmd.none )

        OpenPrompt side ->
            if not model.enabled then
                ( model, Cmd.none )

            else
                let
                    opened =
                        { model
                            | mode = Prompt
                            , promptSide = side
                            , deployTarget = 0
                        }
                            |> recomputeLayout model.playfield.width model.playfield.height
                in
                ( opened
                , Cmd.batch
                    [ sendPinballDomStateCmd True False
                    , sendBlurCmd
                    ]
                )

        StartGame ->
            startGame model

        PauseGame ->
            pauseGame model

        ResumeGame ->
            resumeGame model

        RestartGame ->
            startGame model

        ExitGame ->
            exitGame model

        ToggleSound ->
            let
                nextEnabled =
                    not model.soundEnabled
            in
            ( { model | soundEnabled = nextEnabled }
            , Cmd.batch
                [ sendPinballAudioStateCmd nextEnabled (model.mode == Playing)
                , sfxCmd nextEnabled "start" 1
                ]
            )

        NudgeOrLaunch ->
            ( nudgeOrLaunch model, Cmd.none )

        PlungerDown ->
            if model.mode == Playing && model.ballState == OnPlunger then
                ( { model | plungerHeld = True }, Cmd.none )

            else
                ( model, Cmd.none )

        PlungerUp ->
            releasePlunger model

        DismissNudge ->
            ( { model | nudged = True, showNudge = False }
            , sendPinballNudgeCookieCmd
            )

        WingPointerDown side ->
            if model.mode == Playing then
                case side of
                    LeftSide ->
                        ( { model
                            | leftPressed = True
                            , rollovers =
                                if not model.leftPressed then
                                    rotateRollovers LeftSide model.rollovers

                                else
                                    model.rollovers
                            , leds = pulseLed "ACT" model.nowMs model.leds
                          }
                        , flipperSoundCmd model model.leftPressed
                        )

                    RightSide ->
                        ( { model
                            | rightPressed = True
                            , rollovers =
                                if not model.rightPressed then
                                    rotateRollovers RightSide model.rollovers

                                else
                                    model.rollovers
                            , leds = pulseLed "ACT" model.nowMs model.leds
                          }
                        , flipperSoundCmd model model.rightPressed
                        )

            else
                update (OpenPrompt side) model

        PointerUpGlobal ->
            let
                ( mAfterPlunger, launchCmd ) =
                    releasePlunger model
            in
            if mAfterPlunger.leftPressed || mAfterPlunger.rightPressed then
                ( { mAfterPlunger | leftPressed = False, rightPressed = False }
                , launchCmd
                )

            else
                ( mAfterPlunger, launchCmd )

        TouchFlipperDown side pid ->
            case side of
                LeftSide ->
                    ( { model
                        | leftPointers = Set.insert pid model.leftPointers
                        , leftPressed = True
                        , rollovers =
                            if model.mode == Playing && not model.leftPressed then
                                rotateRollovers LeftSide model.rollovers

                            else
                                model.rollovers
                      }
                    , flipperSoundCmd model model.leftPressed
                    )

                RightSide ->
                    ( { model
                        | rightPointers = Set.insert pid model.rightPointers
                        , rightPressed = True
                        , rollovers =
                            if model.mode == Playing && not model.rightPressed then
                                rotateRollovers RightSide model.rollovers

                            else
                                model.rollovers
                      }
                    , flipperSoundCmd model model.rightPressed
                    )

        TouchFlipperUp side pid ->
            case side of
                LeftSide ->
                    let
                        nextSet =
                            Set.remove pid model.leftPointers
                    in
                    ( { model
                        | leftPointers = nextSet
                        , leftPressed = not (Set.isEmpty nextSet)
                      }
                    , Cmd.none
                    )

                RightSide ->
                    let
                        nextSet =
                            Set.remove pid model.rightPointers
                    in
                    ( { model
                        | rightPointers = nextSet
                        , rightPressed = not (Set.isEmpty nextSet)
                      }
                    , Cmd.none
                    )

        KeyDown key code ->
            if not model.enabled || model.mode == Idle then
                ( model, Cmd.none )

            else if key == "Escape" then
                exitGame model

            else if String.toLower key == "m" then
                update ToggleSound model

            else if model.mode == Paused then
                if key == "Enter" || key == " " || String.toLower key == "p" then
                    resumeGame model

                else
                    ( model, Cmd.none )

            else if model.mode == Prompt then
                if key == "Enter" || key == " " then
                    case model.savedGame of
                        Just _ ->
                            resumeGame model

                        Nothing ->
                            startGame model

                else
                    ( model, Cmd.none )

            else if model.mode == GameOver then
                if key == "Enter" || key == " " then
                    startGame model

                else
                    ( model, Cmd.none )

            else if model.mode == Playing then
                let
                    lower =
                        String.toLower key
                in
                if lower == "p" then
                    pauseGame model

                else if code == "ArrowLeft" || code == "ShiftLeft" || lower == "a" || lower == "z" then
                    ( { model
                        | leftPressed = True
                        , rollovers =
                            if not model.leftPressed then
                                rotateRollovers LeftSide model.rollovers

                            else
                                model.rollovers
                        , leds =
                            if not model.leftPressed then
                                pulseLed "ACT" model.nowMs model.leds

                            else
                                model.leds
                      }
                    , flipperSoundCmd model model.leftPressed
                    )

                else if code == "ArrowRight" || code == "ShiftRight" || lower == "d" || lower == "/" then
                    ( { model
                        | rightPressed = True
                        , rollovers =
                            if not model.rightPressed then
                                rotateRollovers RightSide model.rollovers

                            else
                                model.rollovers
                        , leds =
                            if not model.rightPressed then
                                pulseLed "ACT" model.nowMs model.leds

                            else
                                model.leds
                      }
                    , flipperSoundCmd model model.rightPressed
                    )

                else if code == "ArrowDown" || key == "ArrowDown" then
                    if model.ballState == OnPlunger then
                        ( { model | plungerHeld = True }, Cmd.none )

                    else
                        ( model, Cmd.none )

                else if code == "Space" || lower == " " then
                    if model.ballState == OnPlunger then
                        ( { model | plungerHeld = True }, Cmd.none )

                    else
                        ( nudgeOrLaunch model, Cmd.none )

                else
                    ( model, Cmd.none )

            else
                ( model, Cmd.none )

        KeyUp key code ->
            if model.mode /= Playing then
                ( model, Cmd.none )

            else
                let
                    lower =
                        String.toLower key
                in
                if code == "ArrowLeft" || code == "ShiftLeft" || lower == "a" || lower == "z" then
                    ( { model | leftPressed = False }, Cmd.none )

                else if code == "ArrowRight" || code == "ShiftRight" || lower == "d" || lower == "/" then
                    ( { model | rightPressed = False }, Cmd.none )

                else if code == "Space" || lower == " " || code == "ArrowDown" || key == "ArrowDown" then
                    releasePlunger model

                else
                    ( model, Cmd.none )

        OptInToggled checked ->
            let
                ( nextNudged, nextShowNudge, nudgeCmd ) =
                    if checked then
                        ( True, False, sendPinballNudgeCookieCmd )

                    else
                        ( model.nudged, model.showNudge, Cmd.none )
            in
            ( { model
                | submitOptIn = checked
                , nudged = nextNudged
                , showNudge = nextShowNudge
              }
            , Cmd.batch
                [ sendPinballStorageCmd submitOptKey
                    (if checked then
                        "true"

                     else
                        "false"
                    )
                , nudgeCmd
                ]
            )

        UsernameChanged val ->
            ( { model | usernameInput = String.left 12 val }, Cmd.none )

        EditUsernameClicked ->
            ( { model | editingUsername = True, usernameInput = model.username }, Cmd.none )

        CancelEditUsername ->
            ( { model | editingUsername = False, usernameInput = model.username }, Cmd.none )

        SubmitScoreForm ->
            submitScore True model

        PasskeyRegisterClicked ->
            startPasskeyRegister model

        PasskeyLoginClicked ->
            startPasskeyLogin model

        PasskeyLogoutClicked ->
            startPasskeyLogout model

        GotPasskeyResult val ->
            handleGotPasskeyResult val model

        GotLeaderboard res ->
            handleGotLeaderboard res model

        GotSubmitScore res ->
            handleGotSubmitScore res model

        GotTurnstileToken val ->
            handleGotTurnstileToken val model

        GotPresence res ->
            case res of
                Ok liveCount ->
                    ( { model
                        | livePlayers =
                            if model.mode == Playing then
                                max 1 liveCount

                            else
                                max 0 liveCount
                      }
                    , Cmd.none
                    )

                Err _ ->
                    ( model, Cmd.none )

        PresenceTick _ ->
            if model.mode == Playing then
                ( model, sendPresence model.presenceUrl model.sessionId True )

            else
                ( model, Cmd.none )


keyDownDecoder : Decoder Msg
keyDownDecoder =
    Decode.map4
        (\key code tagName editable ->
            let
                upperTag =
                    String.toUpper (Maybe.withDefault "" tagName)
            in
            if Maybe.withDefault False editable || upperTag == "INPUT" || upperTag == "TEXTAREA" || upperTag == "SELECT" then
                NoOp

            else
                KeyDown key code
        )
        (Decode.field "key" Decode.string)
        (Decode.oneOf [ Decode.field "code" Decode.string, Decode.succeed "" ])
        (Decode.maybe (Decode.at [ "target", "tagName" ] Decode.string))
        (Decode.maybe (Decode.at [ "target", "isContentEditable" ] Decode.bool))


keyUpDecoder : Decoder Msg
keyUpDecoder =
    Decode.map2 KeyUp
        (Decode.field "key" Decode.string)
        (Decode.oneOf [ Decode.field "code" Decode.string, Decode.succeed "" ])


subscriptions : Model -> Sub Msg
subscriptions model =
    let
        isAnimating =
            model.mode == Playing
                || model.deploy /= model.deployTarget
                || not (List.isEmpty model.particles)
                || not (List.isEmpty model.floaters)
    in
    Sub.batch
        [ Browser.Events.onResize Resized
        , pinballTargetsScanned TargetsScanned
        , if model.enabled then
            Sub.batch
                [ pinballTurnstileToken GotTurnstileToken
                , pinballLivePlayers (\n -> GotPresence (Ok n))
                , pinballPasskeyResult GotPasskeyResult
                ]

          else
            Sub.none
        , if model.enabled && (not model.reducedMotion || model.mode == Playing) then
            Time.every 1600 SysTick

          else
            Sub.none
        , if model.enabled && isAnimating then
            Browser.Events.onAnimationFrameDelta Frame

          else
            Sub.none
        , if model.enabled && model.isDesktop && not isAnimating && not model.reducedMotion then
            Time.every 220 LedTick

          else
            Sub.none
        , if model.enabled && model.mode /= Idle then
            Sub.batch
                [ Browser.Events.onKeyDown keyDownDecoder
                , Browser.Events.onKeyUp keyUpDecoder
                ]

          else
            Sub.none
        , if model.enabled && model.mode == Playing && model.isDesktop then
            Browser.Events.onMouseUp (Decode.succeed PointerUpGlobal)

          else
            Sub.none
        , if model.mode == Playing then
            Time.every 25000 PresenceTick

          else
            Sub.none
        ]


view : Model -> Html Msg
view =
    Pinball.View.view
