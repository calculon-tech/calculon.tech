module Pinball.Types exposing
    ( Ball
    , BallState(..)
    , BoardLightMode(..)
    , BoardRow
    , BoardStatus
    , Flipper
    , Floater
    , HitLogEntry
    , LeaderboardPayload
    , Led
    , LedTone(..)
    , LightRing
    , MascotBumper
    , Mode(..)
    , Model
    , Msg(..)
    , Particle
    , PendingScoreSubmit
    , PinballFlags
    , Playfield
    , Point
    , PopBumper
    , Rail
    , Rollover
    , SavedGame
    , ScanPayload
    , Side(..)
    , Spinner
    , Target
    , Tunnel
    , boardLightModeName
    , clampFloat
    , decodeLeaderboardPayload
    , decodeScanPayload
    , easeOutCubic
    , encodeSavedGame
    , formatScore
    , highScoreKey
    , lerp
    , minDesktopWidth
    , nextBoardLightMode
    , nextRand
    , plungerLaneWidth
    , shrinkScale
    , submitOptKey
    , usernameKey
    )

import Http
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Set exposing (Set)
import Time


minDesktopWidth : Float
minDesktopWidth =
    1100


shrinkScale : Float
shrinkScale =
    0.68


plungerLaneWidth : Float
plungerLaneWidth =
    26


highScoreKey : String
highScoreKey =
    "calculon_pinball_highscore"


usernameKey : String
usernameKey =
    "calculon_pinball_username"


submitOptKey : String
submitOptKey =
    "calculon_pinball_submit_opt"


type alias SavedGame =
    { score : Int
    , balls : Int
    , combo : Int
    , hits : Int
    , playSeconds : Float
    , ballStateKind : String
    , rx : Float
    , ry : Float
    , vx : Float
    , vy : Float
    , hitLog : List HitLogEntry
    }


type alias PinballFlags =
    { width : Float
    , height : Float
    , highScore : Int
    , username : String
    , submitOptIn : Bool
    , nudged : Bool
    , savedGame : Maybe SavedGame
    , sessionId : String
    , passkeySupported : Bool
    }


type Mode
    = Idle
    | Prompt
    | Playing
    | Paused
    | GameOver


type Side
    = LeftSide
    | RightSide


type LedTone
    = LedGreen
    | LedAmber
    | LedGold


type BoardLightMode
    = LightAmber
    | LightCyan
    | LightEmerald
    | LightMagenta
    | LightHyper


boardLightModeName : BoardLightMode -> String
boardLightModeName mode =
    case mode of
        LightAmber ->
            "amber"

        LightCyan ->
            "cyan"

        LightEmerald ->
            "emerald"

        LightMagenta ->
            "magenta"

        LightHyper ->
            "hyper"


nextBoardLightMode : BoardLightMode -> BoardLightMode
nextBoardLightMode mode =
    case mode of
        LightAmber ->
            LightCyan

        LightCyan ->
            LightEmerald

        LightEmerald ->
            LightMagenta

        LightMagenta ->
            LightHyper

        LightHyper ->
            LightAmber


type alias Point =
    { x : Float
    , y : Float
    }


type alias Playfield =
    { width : Float
    , height : Float
    , statusH : Float
    , leftWingW : Float
    , rightWingW : Float
    , idleWingW : Float
    , tableLeft : Float
    , tableRight : Float
    , tableTop : Float
    , tableBottom : Float
    }


type alias Flipper =
    { side : Side
    , baseX : Float
    , baseY : Float
    , parkedX : Float
    , parkedY : Float
    , parkedLen : Float
    , deployedX : Float
    , deployedY : Float
    , deployedLen : Float
    , x : Float
    , y : Float
    , length : Float
    , radius : Float
    , restAngle : Float
    , activeAngle : Float
    , angle : Float
    , omega : Float
    }


type alias Rail =
    { ax : Float
    , ay : Float
    , bx : Float
    , by : Float
    , isSlingshot : Bool
    }


type alias Target =
    { x : Float
    , y : Float
    , w : Float
    , h : Float
    , word : String
    , hitFlash : Float
    , cooldown : Float
    , lit : Bool
    , hitCount : Int
    , kick : Float
    }


type alias Rollover =
    { x : Float
    , y : Float
    , r : Float
    , label : String
    , lit : Bool
    , pulse : Float
    , cooldown : Float
    , mode : BoardLightMode
    }


type alias Spinner =
    { x : Float
    , y : Float
    , halfW : Float
    , angle : Float
    , spinVel : Float
    , spinAccum : Float
    , pulse : Float
    , cooldown : Float
    }


type alias LightRing =
    { x : Float
    , y : Float
    , r : Float
    , litCount : Int
    , rank : Int
    , mode : BoardLightMode
    , waveTimer : Float
    , showTimer : Float
    , wordProgress : Int
    }


type alias MascotBumper =
    { x : Float
    , y : Float
    , r : Float
    , hitFlash : Float
    }


type BallState
    = OnPlunger
    | InPlay
    | InTunnel { exitIdx : Int, timer : Float }


type alias Ball =
    { x : Float
    , y : Float
    , vx : Float
    , vy : Float
    , r : Float
    , trail : List Point
    , exitedLane : Bool
    , tunnelCooldown : Float
    }


type alias Tunnel =
    { x : Float
    , y : Float
    , r : Float
    , label : String
    , pulse : Float
    }


type alias PopBumper =
    { x : Float
    , y : Float
    , r : Float
    , hitFlash : Float
    }


type alias Particle =
    { x : Float
    , y : Float
    , vx : Float
    , vy : Float
    , life : Float
    , size : Float
    , bright : Bool
    }


type alias Floater =
    { x : Float
    , y : Float
    , vy : Float
    , life : Float
    , text : String
    }


type alias HitLogEntry =
    { word : String
    , pts : Int
    }


type alias Led =
    { id : Int
    , label : String
    , tone : LedTone
    , steady : Bool
    , period : Float
    , nextToggle : Float
    , on : Bool
    , boostUntil : Float
    }


type alias BoardRow =
    { rank : Int
    , name : String
    , score : Int
    , verified : Bool
    }


type alias BoardStatus =
    { text : String
    , isErr : Bool
    }


type alias PendingScoreSubmit =
    { name : String
    , score : Int
    }


type alias LeaderboardPayload =
    { top : List BoardRow
    , total : Int
    , you : Maybe BoardRow
    , turnstileSiteKey : Maybe String
    , authenticatedUser : Maybe String
    }


type alias ScanPayload =
    { targets : List Target
    , mascotBumper : Maybe MascotBumper
    }


type alias Model =
    { enabled : Bool
    , isDesktop : Bool
    , reducedMotion : Bool
    , scoresUrl : String
    , presenceUrl : String
    , mode : Mode
    , soundEnabled : Bool
    , promptSide : Side
    , savedGame : Maybe SavedGame
    , livePlayers : Int
    , sessionId : String
    , tick : Int
    , nowMs : Float
    , clockPosix : Time.Posix
    , timeZone : Time.Zone
    , seed : Int
    , deploy : Float
    , deployTarget : Float
    , playfield : Playfield
    , flippers : List Flipper
    , rails : List Rail
    , mascotGuards : List Rail
    , tunnels : List Tunnel
    , popBumpers : List PopBumper
    , rollovers : List Rollover
    , spinner : Spinner
    , lightRing : LightRing
    , targets : List Target
    , mascotBumper : Maybe MascotBumper
    , ball : Maybe Ball
    , ballState : BallState
    , plungerCharge : Float
    , plungerHeld : Bool
    , particles : List Particle
    , floaters : List Floater
    , leds : List Led
    , leftPressed : Bool
    , rightPressed : Bool
    , leftPointers : Set Int
    , rightPointers : Set Int
    , score : Int
    , highScore : Int
    , balls : Int
    , combo : Int
    , hits : Int
    , hitLog : List HitLogEntry
    , lastHitMs : Float
    , playSeconds : Float
    , relaunchTimer : Float
    , stuckTimer : Float
    , launchDelay : Float
    , nudged : Bool
    , showNudge : Bool
    , username : String
    , usernameInput : String
    , submitOptIn : Bool
    , submitting : Bool
    , boardLoaded : Bool
    , globalBoard : List BoardRow
    , globalTotal : Int
    , globalYou : Maybe BoardRow
    , boardStatus : Maybe BoardStatus
    , turnstileSiteKey : Maybe String
    , pendingScoreSubmit : Maybe PendingScoreSubmit
    , passkeySupported : Bool
    , passkeyUser : Maybe String
    , passkeyBusy : Bool
    , editingUsername : Bool
    }


type Msg
    = Resized Int Int
    | GotTimeZone Time.Zone
    | GotInitialTime Time.Posix
    | SysTick Time.Posix
    | LedTick Time.Posix
    | Frame Float
    | TargetsScanned Decode.Value
    | OpenPrompt Side
    | StartGame
    | PauseGame
    | ResumeGame
    | RestartGame
    | ExitGame
    | ToggleSound
    | NudgeOrLaunch
    | PlungerDown
    | PlungerUp
    | DismissNudge
    | WingPointerDown Side
    | PointerUpGlobal
    | TouchFlipperDown Side Int
    | TouchFlipperUp Side Int
    | KeyDown String String
    | KeyUp String String
    | OptInToggled Bool
    | UsernameChanged String
    | EditUsernameClicked
    | CancelEditUsername
    | SubmitScoreForm
    | PasskeyRegisterClicked
    | PasskeyLoginClicked
    | PasskeyLogoutClicked
    | GotPasskeyResult Decode.Value
    | GotLeaderboard (Result Http.Error LeaderboardPayload)
    | GotSubmitScore (Result String LeaderboardPayload)
    | GotTurnstileToken Decode.Value
    | GotPresence (Result Http.Error Int)
    | PresenceTick Time.Posix
    | NoOp



-- MATH & FORMATTING HELPERS


clampFloat : Float -> Float -> Float -> Float
clampFloat lo hi v =
    if v < lo then
        lo

    else if v > hi then
        hi

    else
        v


lerp : Float -> Float -> Float -> Float
lerp a b t =
    a + (b - a) * t


easeOutCubic : Float -> Float
easeOutCubic t =
    let
        u =
            1 - clampFloat 0 1 t
    in
    1 - u * u * u


formatScore : Int -> String
formatScore n =
    String.padLeft 6 '0' (String.fromInt (max 0 n))


nextRand : Int -> ( Float, Int )
nextRand seed =
    let
        raw =
            modBy 2147483647 (abs (seed * 48271 + 12345))

        s =
            if raw == 0 then
                1

            else
                raw
    in
    ( toFloat s / 2147483647, s )



-- DECODERS


decodeTarget : Decoder Target
decodeTarget =
    Decode.map5
        (\x y w h word ->
            { x = x
            , y = y
            , w = w
            , h = h
            , word = word
            , hitFlash = 0
            , cooldown = 0
            , lit = False
            , hitCount = 0
            , kick = 0
            }
        )
        (Decode.field "x" Decode.float)
        (Decode.field "y" Decode.float)
        (Decode.field "w" Decode.float)
        (Decode.field "h" Decode.float)
        (Decode.field "word" Decode.string)


decodeMascotBumper : Decoder MascotBumper
decodeMascotBumper =
    Decode.map3
        (\x y r ->
            { x = x
            , y = y
            , r = r
            , hitFlash = 0
            }
        )
        (Decode.field "x" Decode.float)
        (Decode.field "y" Decode.float)
        (Decode.field "r" Decode.float)


decodeScanPayload : Decoder ScanPayload
decodeScanPayload =
    Decode.map2 ScanPayload
        (Decode.field "targets" (Decode.list decodeTarget))
        (Decode.field "mascotBumper" (Decode.nullable decodeMascotBumper))


decodeBoardRow : Decoder BoardRow
decodeBoardRow =
    Decode.map4 BoardRow
        (Decode.field "rank" Decode.int)
        (Decode.field "name" Decode.string)
        (Decode.field "score" Decode.int)
        (Decode.oneOf [ Decode.field "verified" Decode.bool, Decode.succeed False ])


decodeLeaderboardPayload : Decoder LeaderboardPayload
decodeLeaderboardPayload =
    Decode.map5
        (\top maybeTotal you turnstileSiteKey authenticatedUser ->
            { top = top
            , total = Maybe.withDefault (List.length top) maybeTotal
            , you = you
            , turnstileSiteKey = turnstileSiteKey
            , authenticatedUser = authenticatedUser
            }
        )
        (Decode.oneOf [ Decode.field "top" (Decode.list decodeBoardRow), Decode.succeed [] ])
        (Decode.maybe (Decode.field "total" Decode.int))
        (Decode.oneOf [ Decode.field "you" (Decode.nullable decodeBoardRow), Decode.succeed Nothing ])
        (Decode.oneOf [ Decode.field "turnstileSiteKey" (Decode.nullable Decode.string), Decode.succeed Nothing ])
        (Decode.oneOf [ Decode.field "authenticatedUser" (Decode.nullable Decode.string), Decode.succeed Nothing ])


encodeHitLogEntry : HitLogEntry -> Encode.Value
encodeHitLogEntry entry =
    Encode.object
        [ ( "word", Encode.string entry.word )
        , ( "pts", Encode.int entry.pts )
        ]


encodeSavedGame : SavedGame -> Encode.Value
encodeSavedGame saved =
    Encode.object
        [ ( "score", Encode.int saved.score )
        , ( "balls", Encode.int saved.balls )
        , ( "combo", Encode.int saved.combo )
        , ( "hits", Encode.int saved.hits )
        , ( "playSeconds", Encode.float saved.playSeconds )
        , ( "ballStateKind", Encode.string saved.ballStateKind )
        , ( "rx", Encode.float saved.rx )
        , ( "ry", Encode.float saved.ry )
        , ( "vx", Encode.float saved.vx )
        , ( "vy", Encode.float saved.vy )
        , ( "hitLog", Encode.list encodeHitLogEntry saved.hitLog )
        ]
