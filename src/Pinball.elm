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
import Pinball.Leaderboard
    exposing
        ( fetchLeaderboardCmd
        , handleGotLeaderboard
        , handleGotSubmitScore
        , scoresApiUrl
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
        , stepPhysics
        )
import Pinball.Rack exposing (initLeds, pulseAllLeds, pulseLed, stepLeds)
import Pinball.Types
    exposing
        ( BallState(..)
        , Mode(..)
        , Msg(..)
        , Side(..)
        , clampFloat
        , decodeScanPayload
        , highScoreKey
        , minDesktopWidth
        , nextRand
        , submitOptKey
        )
import Pinball.View
import Ports
    exposing
        ( pinballTargetsScanned
        , sendBlurCmd
        , sendPinballAudioStateCmd
        , sendPinballDomStateCmd
        , sendPinballNudgeCookieCmd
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
            buildGeometry pf isDesktop 0 []

        apiUrl =
            scoresApiUrl siteOrigin

        cleanUser =
            String.left 12 flags.username

        model : Model
        model =
            { enabled = enabled
            , isDesktop = isDesktop
            , reducedMotion = reducedMotion
            , scoresUrl = apiUrl
            , mode = Idle
            , soundEnabled = False
            , promptSide = LeftSide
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
            }
    in
    ( model
    , Cmd.batch
        [ Task.perform GotTimeZone Time.here
        , Task.perform GotInitialTime Time.now
        , fetchLeaderboardCmd apiUrl cleanUser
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
            buildGeometry pf isDesktop model.deploy model.flippers
    in
    { model
        | enabled = enabled
        , isDesktop = isDesktop
        , playfield = pf
        , flippers = geom.flippers
        , rails = geom.rails
        , tunnels = geom.tunnels
        , popBumpers = geom.popBumpers
    }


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

            started =
                { model
                    | mode = Playing
                    , deployTarget = 1
                    , score = 0
                    , balls = 3
                    , combo = 1
                    , hits = 0
                    , hitLog = []
                    , lastHitMs = -10000
                    , particles = []
                    , floaters = []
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
            [ sendPinballDomStateCmd True True
            , sendPinballAudioStateCmd model.soundEnabled True
            , sfxCmd model.soundEnabled "start" 1
            , sendBlurCmd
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
        , sendPinballAudioStateCmd model.soundEnabled False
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
        , sendPinballDomStateCmd True False
        , sendPinballAudioStateCmd model.soundEnabled False
        , sfxCmd model.soundEnabled "gameover" 1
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
                in
                if outcome.gameOver then
                    let
                        ( overModel, overCmd ) =
                            showGameOver outcome.model
                    in
                    ( overModel
                    , Cmd.batch (launchScanCmd :: highCmd :: winkCmd :: nudgeCmd :: overCmd :: sfxCmds)
                    )

                else
                    ( outcome.model
                    , Cmd.batch (launchScanCmd :: highCmd :: winkCmd :: nudgeCmd :: sfxCmds)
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
                            , leds = pulseLed "ACT" model.nowMs model.leds
                          }
                        , flipperSoundCmd model model.leftPressed
                        )

                    RightSide ->
                        ( { model
                            | rightPressed = True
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
                      }
                    , flipperSoundCmd model model.leftPressed
                    )

                RightSide ->
                    ( { model
                        | rightPointers = Set.insert pid model.rightPointers
                        , rightPressed = True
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

            else if model.mode == Prompt || model.mode == GameOver then
                if key == "Enter" || key == " " then
                    startGame model

                else
                    ( model, Cmd.none )

            else if model.mode == Playing then
                let
                    lower =
                        String.toLower key
                in
                if code == "ArrowLeft" || code == "ShiftLeft" || lower == "a" || lower == "z" then
                    ( { model
                        | leftPressed = True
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

        SubmitScoreForm ->
            submitScore True model

        GotLeaderboard res ->
            handleGotLeaderboard res model

        GotSubmitScore res ->
            handleGotSubmitScore res model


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
        ]


view : Model -> Html Msg
view =
    Pinball.View.view
