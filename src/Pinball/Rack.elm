module Pinball.Rack exposing
    ( initLeds
    , pulseAllLeds
    , pulseLed
    , renderPsText
    , renderTopText
    , stepLeds
    , viewConsoleBlade
    , viewSwitchUnit
    )

import Dict exposing (Dict)
import Html exposing (Html, div, pre, span, text)
import Html.Attributes exposing (attribute, class)
import Pinball.Types
    exposing
        ( Led
        , LedTone(..)
        , clampFloat
        , nextRand
        )
import Time


type alias TopProc =
    { pid : Int
    , user : String
    , baseCpu : Float
    , mem : Float
    , cmd : String
    }


type alias PsProc =
    { user : String
    , pid : Int
    , cpu : Float
    , mem : Float
    , stat : String
    , cmd : String
    }


topProcs : List TopProc
topProcs =
    [ { pid = 1042, user = "calculon", baseCpu = 4.2, mem = 3.1, cmd = "calculond" }
    , { pid = 819, user = "www", baseCpu = 2.1, mem = 4.8, cmd = "httpd" }
    , { pid = 412, user = "root", baseCpu = 1.4, mem = 2.8, cmd = "switchd" }
    , { pid = 1337, user = "guest", baseCpu = 0.9, mem = 1.2, cmd = "pinballd" }
    , { pid = 604, user = "root", baseCpu = 0.6, mem = 1.5, cmd = "netd" }
    , { pid = 951, user = "guest", baseCpu = 0.5, mem = 2.2, cmd = "elm-runtime" }
    , { pid = 211, user = "root", baseCpu = 0.2, mem = 0.4, cmd = "systemd-logd" }
    , { pid = 508, user = "root", baseCpu = 0.1, mem = 0.3, cmd = "sshd" }
    ]


psProcs : List PsProc
psProcs =
    [ { user = "root", pid = 1, cpu = 0.1, mem = 0.4, stat = "Ss", cmd = "/sbin/init --amber" }
    , { user = "root", pid = 318, cpu = 0.3, mem = 1.1, stat = "Ssl", cmd = "netd --if=eth0" }
    , { user = "www", pid = 819, cpu = 2.1, mem = 4.8, stat = "Ssl", cmd = "httpd --port 443" }
    , { user = "calculon", pid = 1042, cpu = 4.2, mem = 3.1, stat = "Sl", cmd = "calculond --rack=01" }
    , { user = "guest", pid = 1337, cpu = 0.9, mem = 1.2, stat = "R+", cmd = "pinballd --idle" }
    , { user = "guest", pid = 1409, cpu = 0.4, mem = 0.9, stat = "S", cmd = "tty0 -shell /bin/elm" }
    , { user = "root", pid = 1520, cpu = 0.2, mem = 0.6, stat = "I<", cmd = "[kworker/u8:2-arm]" }
    , { user = "nobody", pid = 1688, cpu = 0.1, mem = 0.3, stat = "S", cmd = "switchd --ports=24" }
    ]


type alias StatusDef =
    { label : String
    , tone : LedTone
    , steady : Bool
    , period : Float
    }


statusDefs : List StatusDef
statusDefs =
    [ { label = "PWR", tone = LedGreen, steady = True, period = 0 }
    , { label = "SYS", tone = LedAmber, steady = True, period = 0 }
    , { label = "ACT", tone = LedGold, steady = False, period = 420 }
    , { label = "10G", tone = LedGreen, steady = False, period = 780 }
    ]


switchPortCount : Int
switchPortCount =
    12


switchLedsForOffset : Int -> List Led
switchLedsForOffset baseId =
    let
        statusLeds =
            List.indexedMap
                (\idx def ->
                    { id = baseId + idx
                    , label = def.label
                    , tone = def.tone
                    , steady = def.steady
                    , period = def.period
                    , nextToggle = 0
                    , on = def.steady
                    , boostUntil = 0
                    }
                )
                statusDefs

        portLeds =
            List.range 0 (switchPortCount - 1)
                |> List.filter (\i -> modBy 5 i /= 4)
                |> List.map
                    (\i ->
                        { id = baseId + 4 + i
                        , label = "PORT"
                        , tone = LedAmber
                        , steady = False
                        , period = toFloat (260 + modBy 900 (i * 197))
                        , nextToggle = 0
                        , on = modBy 2 i == 0
                        , boostUntil = 0
                        }
                    )
    in
    statusLeds ++ portLeds


initLeds : List Led
initLeds =
    switchLedsForOffset 0 ++ switchLedsForOffset 20


pulseLed : String -> Float -> List Led -> List Led
pulseLed label nowMs leds =
    List.map
        (\led ->
            if led.label == label then
                { led | boostUntil = nowMs + 220 }

            else
                led
        )
        leds


pulseAllLeds : Float -> List Led -> List Led
pulseAllLeds nowMs leds =
    List.indexedMap
        (\i led ->
            { led | boostUntil = nowMs + 260 + toFloat (modBy 6 i) * 45 }
        )
        leds


stepLeds : Bool -> Float -> Int -> List Led -> ( List Led, Int )
stepLeds reduced nowMs seed leds =
    List.foldr
        (\led ( acc, curSeed ) ->
            if nowMs < led.boostUntil then
                ( led :: acc, curSeed )

            else if led.steady || reduced then
                ( { led | on = led.steady } :: acc, curSeed )

            else if nowMs >= led.nextToggle then
                let
                    ( r, nextSeed ) =
                        nextRand curSeed

                    base =
                        if led.period > 0 then
                            led.period

                        else
                            700
                in
                ( { led
                    | on = not led.on
                    , nextToggle = nowMs + base * (0.35 + r * 1.25)
                  }
                    :: acc
                , nextSeed
                )

            else
                ( led :: acc, curSeed )
        )
        ( [], seed )
        leds



-- FORMATTING HELPERS


padStart : Int -> String -> String
padStart len str =
    String.padLeft len ' ' str


padEnd : Int -> String -> String
padEnd len str =
    String.padRight len ' ' str


formatFixed1 : Float -> String
formatFixed1 v =
    let
        tenths =
            round (v * 10)

        whole =
            tenths // 10

        frac =
            abs (remainderBy 10 tenths)
    in
    String.fromInt whole ++ "." ++ String.fromInt frac


formatFixed2 : Float -> String
formatFixed2 v =
    let
        hundredths =
            round (v * 100)

        whole =
            hundredths // 100

        frac =
            abs (remainderBy 100 hundredths)
    in
    String.fromInt whole ++ "." ++ String.padLeft 2 '0' (String.fromInt frac)


formatTime : Time.Zone -> Time.Posix -> String
formatTime zone posix =
    let
        h =
            String.padLeft 2 '0' (String.fromInt (Time.toHour zone posix))

        m =
            String.padLeft 2 '0' (String.fromInt (Time.toMinute zone posix))

        s =
            String.padLeft 2 '0' (String.fromInt (Time.toSecond zone posix))
    in
    h ++ ":" ++ m ++ ":" ++ s


meterBar : Float -> Int -> String
meterBar ratio width =
    let
        filled =
            clamp 0 width (round (ratio * toFloat width))
    in
    "[" ++ String.repeat filled "|" ++ String.repeat (width - filled) "." ++ "]"


renderTopText : Time.Zone -> Time.Posix -> Int -> Bool -> Int -> String
renderTopText zone posix tick playing score =
    let
        t =
            toFloat tick

        playBoost a =
            if playing then
                a

            else
                0

        l1 =
            formatFixed2 (0.14 + abs (sin (t * 0.37)) * 0.28 + playBoost 0.42)

        l2 =
            formatFixed2 (0.21 + abs (cos (t * 0.19)) * 0.14 + playBoost 0.18)

        l3 =
            formatFixed2 (0.18 + playBoost 0.08)

        usVal =
            2.8 + abs (sin (t * 0.6)) * 4.5 + playBoost 9.4

        syVal =
            1.1 + abs (cos (t * 0.45)) * 1.8 + playBoost 2.1

        us =
            formatFixed1 usVal

        sy =
            formatFixed1 syVal

        idVal =
            max 10 (100 - (toFloat (round (usVal * 10)) / 10) - (toFloat (round (syVal * 10)) / 10))

        idStr =
            formatFixed1 idVal

        usedMem =
            round (4182 + sin (t * 0.25) * 48 + playBoost 128)

        header =
            [ "top - " ++ formatTime zone posix ++ " up 42d, load: " ++ l1 ++ ", " ++ l2 ++ ", " ++ l3
            , "Tasks:  94 total,   "
                ++ (if playing then
                        "2"

                    else
                        "1"
                   )
                ++ " running,  92 sleeping"
            , "%Cpu(s): " ++ padStart 4 us ++ " us, " ++ padStart 4 sy ++ " sy, " ++ padStart 4 idStr ++ " id"
            , "MiB Mem: 16384 total, " ++ padStart 4 (String.fromInt usedMem) ++ " used"
            , ""
            , "  PID USER     %CPU %MEM COMMAND"
            ]

        procLines =
            List.indexedMap
                (\i p ->
                    let
                        jitter =
                            sin (t * 0.8 + toFloat i * 1.7) * 0.6

                        cpu =
                            max 0.1
                                (p.baseCpu
                                    + jitter
                                    + (if playing && p.cmd == "pinballd" then
                                        11.4

                                       else
                                        0
                                      )
                                )

                        cmd =
                            if p.cmd == "pinballd" && playing then
                                "pinballd :" ++ String.fromInt score

                            else
                                p.cmd
                    in
                    padStart 5 (String.fromInt p.pid)
                        ++ " "
                        ++ padEnd 8 p.user
                        ++ " "
                        ++ padStart 4 (formatFixed1 cpu)
                        ++ " "
                        ++ padStart 4 (formatFixed1 p.mem)
                        ++ " "
                        ++ cmd
                )
                topProcs
    in
    String.join "\n" (header ++ procLines)


renderPsText : Int -> Bool -> Int -> String
renderPsText tick playing balls =
    let
        t =
            toFloat tick

        playBoost a =
            if playing then
                a

            else
                0

        cpuRatio =
            clampFloat 0.08 0.96 (0.18 + abs (sin (t * 0.41)) * 0.22 + playBoost 0.34)

        memRatio =
            clampFloat 0.1 0.9 (0.32 + sin (t * 0.17) * 0.04 + playBoost 0.08)

        ioRatio =
            clampFloat 0.05 0.92 (0.1 + abs (cos (t * 0.63)) * 0.18 + playBoost 0.25)

        header =
            [ "CPU " ++ meterBar cpuRatio 10 ++ " " ++ padStart 2 (String.fromInt (round (cpuRatio * 100))) ++ "%"
            , "MEM " ++ meterBar memRatio 10 ++ " " ++ padStart 2 (String.fromInt (round (memRatio * 100))) ++ "%"
            , "I/O " ++ meterBar ioRatio 10 ++ " " ++ padStart 2 (String.fromInt (round (ioRatio * 100))) ++ "%"
            , ""
            , "USER      PID %CPU STAT COMMAND"
            ]

        procLines =
            List.indexedMap
                (\i p ->
                    let
                        cpu =
                            max 0.1
                                (p.cpu
                                    + cos (t * 0.7 + toFloat i * 1.3) * 0.3
                                    + (if playing && p.pid == 1337 then
                                        10.8

                                       else
                                        0
                                      )
                                )

                        cmd =
                            if p.pid == 1337 && playing then
                                "pinballd --balls=" ++ String.fromInt balls

                            else
                                p.cmd
                    in
                    padEnd 8 p.user
                        ++ " "
                        ++ padStart 4 (String.fromInt p.pid)
                        ++ " "
                        ++ padStart 4 (formatFixed1 cpu)
                        ++ " "
                        ++ padEnd 4 p.stat
                        ++ " "
                        ++ cmd
                )
                psProcs
    in
    String.join "\n" (header ++ procLines)



-- VIEWS


ledToneClass : LedTone -> String
ledToneClass tone =
    case tone of
        LedGreen ->
            "pb-led--green"

        LedAmber ->
            "pb-led--amber"

        LedGold ->
            "pb-led--gold"


ledClasses : Float -> String -> Maybe Led -> String
ledClasses nowMs baseCls maybeLed =
    case maybeLed of
        Nothing ->
            baseCls

        Just led ->
            if nowMs < led.boostUntil then
                baseCls ++ " is-on is-boost"

            else if led.on then
                baseCls ++ " is-on"

            else
                baseCls


viewSwitchUnit : String -> String -> Int -> Float -> List Led -> Html msg
viewSwitchUnit modelName unitTag baseId nowMs leds =
    let
        ledMap : Dict Int Led
        ledMap =
            List.map (\l -> ( l.id, l )) leds |> Dict.fromList

        statusRow =
            div [ class "pb-switch-status" ]
                (List.indexedMap
                    (\idx def ->
                        let
                            maybeLed =
                                Dict.get (baseId + idx) ledMap

                            cls =
                                ledClasses nowMs ("pb-led " ++ ledToneClass def.tone) maybeLed
                        in
                        span [ class "pb-sw-st" ]
                            [ span [ class cls ] []
                            , span [] [ text def.label ]
                            ]
                    )
                    statusDefs
                )

        portsGrid =
            div [ class "pb-switch-ports" ]
                (List.range 0 (switchPortCount - 1)
                    |> List.map
                        (\i ->
                            let
                                isActivePort =
                                    modBy 5 i /= 4

                                linkCls =
                                    if isActivePort then
                                        "pb-led pb-led--tiny pb-led--green is-on"

                                    else
                                        "pb-led pb-led--tiny pb-led--green"

                                actCls =
                                    if isActivePort then
                                        ledClasses nowMs "pb-led pb-led--tiny pb-led--amber" (Dict.get (baseId + 4 + i) ledMap)

                                    else
                                        "pb-led pb-led--tiny pb-led--amber"

                                jackCls =
                                    if isActivePort then
                                        "pb-port-jack is-plugged"

                                    else
                                        "pb-port-jack"
                            in
                            div [ class "pb-port" ]
                                [ div [ class "pb-port-leds" ]
                                    [ span [ class linkCls ] []
                                    , span [ class actCls ] []
                                    ]
                                , div [ class jackCls ] []
                                ]
                        )
                )
    in
    div [ class "pb-rack-unit pb-switch", attribute "aria-hidden" "true" ]
        [ span [ class "pb-rack-ear pb-rack-ear--l" ] []
        , div [ class "pb-switch-body" ]
            [ div [ class "pb-switch-top" ]
                [ span [ class "pb-switch-model" ] [ text modelName ]
                , span [ class "pb-switch-u" ] [ text unitTag ]
                ]
            , statusRow
            , portsGrid
            ]
        , span [ class "pb-rack-ear pb-rack-ear--r" ] []
        ]


viewConsoleBlade : String -> String -> String -> String -> Html msg
viewConsoleBlade titleText unitTag extraClass bodyText =
    let
        unitClass =
            if String.isEmpty extraClass then
                "pb-rack-unit pb-console-blade"

            else
                "pb-rack-unit pb-console-blade " ++ extraClass
    in
    div [ class unitClass, attribute "aria-hidden" "true" ]
        [ span [ class "pb-rack-ear pb-rack-ear--l" ] []
        , div [ class "pb-blade-body" ]
            [ div [ class "pb-blade-hdr" ]
                [ span [ class "pb-blade-title" ] [ text titleText ]
                , span [ class "pb-switch-u" ] [ text unitTag ]
                ]
            , pre [ class "pb-readout" ] [ text bodyText ]
            ]
        , span [ class "pb-rack-ear pb-rack-ear--r" ] []
        ]
