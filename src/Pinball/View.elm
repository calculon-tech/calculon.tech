module Pinball.View exposing (view)

import Html exposing (Attribute, Html, aside, button, div, form, input, label, li, node, ol, p, section, span, strong, text, ul)
import Html.Attributes exposing (attribute, autocomplete, checked, class, disabled, hidden, id, maxlength, placeholder, spellcheck, style, title, type_, value)
import Html.Events exposing (custom, on, onCheck, onClick, onInput, onSubmit, preventDefaultOn, stopPropagationOn)
import Json.Decode as Decode
import Pinball.Rack exposing (renderPsText, renderTopText, viewConsoleBlade, viewSwitchUnit)
import Pinball.Svg exposing (viewCanvas)
import Pinball.Types
    exposing
        ( BallState(..)
        , BoardRow
        , Mode(..)
        , Model
        , Msg(..)
        , Side(..)
        , clampFloat
        , formatScore
        )


view : Model -> Html Msg
view model =
    let
        playing =
            model.mode == Playing

        isPrompt =
            model.mode == Prompt || model.mode == GameOver

        stageClasses =
            [ "pinball-stage"
            , if model.enabled then
                "is-enabled"

              else
                ""
            , if model.isDesktop then
                "is-desktop"

              else
                "is-mobile"
            , if isPrompt then
                "is-prompt"

              else
                ""
            , if playing then
                "is-playing"

              else
                ""
            ]
                |> List.filter (not << String.isEmpty)
                |> String.join " "

        showMobilePlay =
            not model.isDesktop && playing

        showMobilePeek =
            not model.isDesktop && model.mode == Idle
    in
    div [ class stageClasses, id "pinball-stage" ]
        [ viewLeftWing model
        , viewRightWing model
        , button
            [ type_ "button"
            , class "pb-peek pb-peek--left"
            , hidden (not showMobilePeek)
            , attribute "aria-label" "Open pinball menu"
            , stopPropagationOn "click" (Decode.succeed ( OpenPrompt LeftSide, True ))
            ]
            []
        , button
            [ type_ "button"
            , class "pb-peek pb-peek--right"
            , hidden (not showMobilePeek)
            , attribute "aria-label" "Open pinball menu"
            , stopPropagationOn "click" (Decode.succeed ( OpenPrompt RightSide, True ))
            ]
            []
        , div
            [ class "pb-touch-zone pb-touch-zone--left"
            , hidden (not showMobilePlay)
            , attribute "aria-hidden" "true"
            , onTouchDown LeftSide
            , onTouchUp "pointerup" LeftSide
            , onTouchUp "pointercancel" LeftSide
            ]
            []
        , div
            [ class "pb-touch-zone pb-touch-zone--right"
            , hidden (not showMobilePlay)
            , attribute "aria-hidden" "true"
            , onTouchDown RightSide
            , onTouchUp "pointerup" RightSide
            , onTouchUp "pointercancel" RightSide
            ]
            []
        , viewCanvas model
        , viewPlungerButton model
        , viewMobileBar model showMobilePlay
        , viewPromptCard model isPrompt
        ]


viewPlungerButton : Model -> Html Msg
viewPlungerButton model =
    let
        showPlunger =
            model.mode == Playing && model.ballState == OnPlunger

        pf =
            model.playfield

        pct =
            String.fromInt (round (clampFloat 0 1 model.plungerCharge * 100)) ++ "%"

        posStyle =
            if model.isDesktop then
                [ style "left" (String.fromFloat (pf.tableRight - 146) ++ "px")
                , style "bottom" (String.fromFloat (pf.statusH + 196) ++ "px")
                ]

            else
                [ style "right" "18px"
                , style "bottom" (String.fromFloat (pf.statusH + 192) ++ "px")
                ]

        btnClass =
            if model.plungerHeld then
                "pb-plunger-btn is-held"

            else
                "pb-plunger-btn"

        labelText =
            if model.plungerHeld then
                "RELEASE!"

            else
                "HOLD TO LAUNCH"
    in
    button
        ([ type_ "button"
         , class btnClass
         , hidden (not showPlunger)
         , attribute "aria-label" "Hold and release to launch pinball"
         , custom "pointerdown"
            (Decode.succeed
                { message = PlungerDown
                , stopPropagation = True
                , preventDefault = True
                }
            )
         , custom "pointerup"
            (Decode.succeed
                { message = PlungerUp
                , stopPropagation = True
                , preventDefault = True
                }
            )
         , on "pointercancel" (Decode.succeed PlungerUp)
         ]
            ++ posStyle
        )
        [ span [ class "pb-plunger-fill", style "width" pct ] []
        , span [ class "pb-plunger-label" ] [ text labelText ]
        , if model.isDesktop then
            span [ class "pb-plunger-hint" ] [ text "SPACE / ↓" ]

          else
            text ""
        ]


onWingPointerDown : Bool -> Side -> Attribute Msg
onWingPointerDown playing side =
    preventDefaultOn "pointerdown"
        (Decode.field "button" Decode.int
            |> Decode.andThen
                (\btn ->
                    if btn == 0 then
                        Decode.succeed ( WingPointerDown side, playing )

                    else
                        Decode.fail "non-primary button"
                )
        )


onTouchDown : Side -> Attribute Msg
onTouchDown side =
    preventDefaultOn "pointerdown"
        (Decode.field "pointerId" Decode.int
            |> Decode.map (\pid -> ( TouchFlipperDown side pid, True ))
        )


onTouchUp : String -> Side -> Attribute Msg
onTouchUp eventName side =
    on eventName
        (Decode.field "pointerId" Decode.int
            |> Decode.map (TouchFlipperUp side)
        )


viewLeftWing : Model -> Html Msg
viewLeftWing model =
    let
        pf =
            model.playfield

        playing =
            model.mode == Playing

        topText =
            renderTopText model.timeZone model.clockPosix model.tick playing model.score
    in
    aside
        [ class "pb-wing pb-wing--left"
        , attribute "aria-label" "Left server rack and pinball launch area"
        , title "Click to play pinball"
        , style "width" (String.fromFloat pf.leftWingW ++ "px")
        , style "bottom" (String.fromFloat pf.statusH ++ "px")
        , onWingPointerDown playing LeftSide
        ]
        [ viewSwitchUnit "SW-01 · 10G-EDGE" "U01" 0 model.nowMs model.leds
        , viewConsoleBlade "TOP · NODE-01" "U02–04" "pb-console-top" topText
        , div [ class "pb-rack-vent" ]
            [ span [ class "pb-vent-label" ] [ text "CLICK RACK TO PLAY PINBALL" ] ]
        ]


viewRightWing : Model -> Html Msg
viewRightWing model =
    let
        pf =
            model.playfield

        playing =
            model.mode == Playing

        psText =
            renderPsText model.tick playing model.balls
    in
    aside
        [ class "pb-wing pb-wing--right"
        , attribute "aria-label" "Right server rack and pinball leaderboard"
        , title "Click rack to play pinball"
        , style "width" (String.fromFloat pf.rightWingW ++ "px")
        , style "bottom" (String.fromFloat pf.statusH ++ "px")
        , onWingPointerDown playing RightSide
        ]
        [ viewSwitchUnit "SW-02 · CORE-SFP" "U01" 20 model.nowMs model.leds
        , viewScorePanel model
        , viewConsoleBlade "PS · DAEMONS" "U05–07" "pb-console-ps" psText
        ]


viewScorePanel : Model -> Html Msg
viewScorePanel model =
    let
        playing =
            model.mode == Playing

        best =
            max model.highScore model.score

        liveRankStr =
            case model.globalYou of
                Just y ->
                    "#" ++ String.fromInt y.rank

                Nothing ->
                    "--"

        youRankText =
            case model.globalYou of
                Just y ->
                    "Global rank #"
                        ++ String.fromInt y.rank
                        ++ (if model.globalTotal > 0 then
                                " of " ++ String.fromInt model.globalTotal

                            else
                                ""
                           )
                        ++ " ("
                        ++ y.name
                        ++ ")"

                Nothing ->
                    if best > 0 then
                        "Local best · not on leaderboard yet"

                    else
                        "Click either rack to play"

        totalText =
            if model.globalTotal > 0 then
                String.fromInt model.globalTotal ++ " players"

            else
                ""

        boardLimit =
            if playing then
                5

            else
                7
    in
    section
        [ class "pb-rack-unit pb-scores-unit"
        , attribute "aria-label" "Pinball Scores and Global Leaderboard"
        , stopPropagationOn "pointerdown" (Decode.succeed ( NoOp, True ))
        ]
        [ span [ class "pb-rack-ear pb-rack-ear--l" ] []
        , div [ class "pb-scores-body" ]
            [ div [ class "pb-sb-hdr" ]
                [ span [ class "pb-sb-title" ] [ text "PINBALL SCORES" ]
                , div [ class "pb-hdr-actions" ]
                    [ viewSfxButton model.soundEnabled
                    , button
                        [ type_ "button"
                        , class "pb-icon-btn"
                        , hidden (not playing)
                        , title "Exit pinball (Esc)"
                        , attribute "aria-label" "Exit pinball"
                        , onClick ExitGame
                        ]
                        [ text "×" ]
                    ]
                ]
            , div [ class "pb-sb-live", hidden (not playing) ]
                [ div [ class "pb-sb-display" ]
                    [ span [ class "pb-sb-label" ] [ text "LIVE SCORE" ]
                    , strong [ class "pb-sb-digits" ] [ text (formatScore model.score) ]
                    ]
                , div [ class "pb-sb-grid" ]
                    [ div [ class "pb-sb-cell" ]
                        [ span [ class "pb-sb-k" ] [ text "BALL" ]
                        , strong [ class "pb-sb-v" ] [ text (String.fromInt model.balls) ]
                        ]
                    , div [ class "pb-sb-cell" ]
                        [ span [ class "pb-sb-k" ] [ text "MULT" ]
                        , strong [ class "pb-sb-v" ] [ text (String.fromInt model.combo ++ "x") ]
                        ]
                    , div [ class "pb-sb-cell" ]
                        [ span [ class "pb-sb-k" ] [ text "HITS" ]
                        , strong [ class "pb-sb-v" ] [ text (String.fromInt model.hits) ]
                        ]
                    , div [ class "pb-sb-cell" ]
                        [ span [ class "pb-sb-k" ] [ text "RANK" ]
                        , strong [ class "pb-sb-v" ] [ text liveRankStr ]
                        ]
                    ]
                , ul [ class "pb-sb-hitlog" ]
                    (model.hitLog
                        |> List.take 3
                        |> List.map
                            (\entry ->
                                li []
                                    [ span [ class "pb-sb-word" ] [ text entry.word ]
                                    , span [ class "pb-sb-pts" ] [ text ("+" ++ String.fromInt entry.pts) ]
                                    ]
                            )
                    )
                ]
            , div [ class "pb-sb-you" ]
                ([ div [ class "pb-sb-you-row" ]
                    [ span [ class "pb-sb-k" ] [ text "YOUR HIGH SCORE" ]
                    , strong [ class "pb-sb-you-val" ] [ text (formatScore best) ]
                    ]
                 , div [ class "pb-sb-you-meta" ] [ text youRankText ]
                 , viewNudgeBanner model.showNudge
                 ]
                    ++ viewOptInAndForm model
                    ++ [ viewBoardStatus model ]
                )
            , div [ class "pb-sb-global" ]
                [ div [ class "pb-sb-global-hdr" ]
                    [ span [ class "pb-sb-k" ] [ text "GLOBAL RANKING" ]
                    , span [ class "pb-sb-total" ] [ text totalText ]
                    ]
                , viewLeaderboardList model boardLimit
                ]
            ]
        , span [ class "pb-rack-ear pb-rack-ear--r" ] []
        ]


viewNudgeBanner : Bool -> Html Msg
viewNudgeBanner showNudge =
    div [ class "pb-sb-nudge", hidden (not showNudge) ]
        [ span [] [ text "Nice run! Upload your high score to the leaderboard." ]
        , button
            [ type_ "button"
            , class "pb-nudge-close"
            , attribute "aria-label" "Dismiss reminder"
            , onClick DismissNudge
            ]
            [ text "×" ]
        ]


viewOptInAndForm : Model -> List (Html Msg)
viewOptInAndForm model =
    [ label [ class "pb-sb-check" ]
        [ input
            [ type_ "checkbox"
            , checked model.submitOptIn
            , onCheck OptInToggled
            ]
            []
        , span [] [ text "Submit to leaderboard" ]
        ]
    , form
        [ class "pb-sb-form"
        , hidden (not model.submitOptIn)
        , onSubmit SubmitScoreForm
        ]
        [ input
            [ type_ "text"
            , class "pb-sb-input"
            , maxlength 12
            , autocomplete False
            , spellcheck False
            , placeholder "username (12)"
            , attribute "aria-label" "Leaderboard username (12 characters max)"
            , value model.usernameInput
            , onInput UsernameChanged
            ]
            []
        , button
            [ type_ "submit"
            , class "pb-sb-submit"
            , disabled model.submitting
            ]
            [ text "Post" ]
        ]
    ]


viewBoardStatus : Model -> Html Msg
viewBoardStatus model =
    case model.boardStatus of
        Nothing ->
            div [ class "pb-sb-status", hidden True ] []

        Just st ->
            div
                [ class
                    (if st.isErr then
                        "pb-sb-status is-err"

                     else
                        "pb-sb-status"
                    )
                , hidden (String.isEmpty st.text)
                ]
                [ text st.text ]


viewLeaderboardList : Model -> Int -> Html Msg
viewLeaderboardList model limit =
    let
        myLower =
            String.toLower model.username

        rows =
            if not model.boardLoaded then
                [ li [ class "pb-sb-empty" ] [ text "Loading scores..." ] ]

            else if List.isEmpty model.globalBoard then
                [ li [ class "pb-sb-empty" ] [ text "No global scores yet. Be #1!" ] ]

            else
                model.globalBoard
                    |> List.take limit
                    |> List.map (viewBoardRow myLower)
    in
    ol [ class "pb-sb-board" ] rows


viewBoardRow : String -> BoardRow -> Html Msg
viewBoardRow myLower row =
    let
        isYou =
            not (String.isEmpty myLower) && String.toLower row.name == myLower
    in
    li
        (if isYou then
            [ class "is-you" ]

         else
            []
        )
        [ span [ class "pb-lb-rank" ] [ text ("#" ++ String.fromInt row.rank) ]
        , span [ class "pb-lb-name" ] [ text row.name ]
        , span [ class "pb-lb-score" ] [ text (formatScore row.score) ]
        ]


viewSfxButton : Bool -> Html Msg
viewSfxButton soundEnabled =
    button
        [ type_ "button"
        , class
            (if soundEnabled then
                "pb-sfx-btn is-on"

             else
                "pb-sfx-btn"
            )
        , title "Toggle synth sound effects (M)"
        , attribute "aria-label"
            (if soundEnabled then
                "Mute pinball sound effects"

             else
                "Enable pinball sound effects"
            )
        , attribute "aria-pressed"
            (if soundEnabled then
                "true"

             else
                "false"
            )
        , onClick ToggleSound
        ]
        [ text
            (if soundEnabled then
                "SFX ON"

             else
                "SFX OFF"
            )
        ]


viewMobileBar : Model -> Bool -> Html Msg
viewMobileBar model visible =
    div [ class "pb-mobile-bar", hidden (not visible) ]
        [ div [ class "pb-mb-stats" ]
            [ span [ class "pb-mb-score" ] [ text (formatScore model.score) ]
            , span [ class "pb-mb-pill" ]
                [ text "BALL "
                , strong [] [ text (String.fromInt model.balls) ]
                ]
            , span [ class "pb-mb-pill" ]
                [ strong [] [ text (String.fromInt model.combo ++ "x") ] ]
            ]
        , div [ class "pb-mb-actions" ]
            [ viewSfxButton model.soundEnabled
            , button
                [ type_ "button"
                , class "pb-mb-btn"
                , onClick NudgeOrLaunch
                ]
                [ text "Nudge" ]
            , button
                [ type_ "button"
                , class "pb-icon-btn"
                , attribute "aria-label" "Exit pinball"
                , onClick ExitGame
                ]
                [ text "×" ]
            ]
        ]


viewPromptCard : Model -> Bool -> Html Msg
viewPromptCard model visible =
    let
        pf =
            model.playfield

        isGameOver =
            model.mode == GameOver

        best =
            max model.highScore model.score

        posAttrs =
            if model.isDesktop then
                case model.promptSide of
                    LeftSide ->
                        [ style "left" (String.fromInt (max 16 (floor ((pf.leftWingW - 236) / 2))) ++ "px")
                        , style "right" "auto"
                        ]

                    RightSide ->
                        [ style "right" (String.fromInt (max 16 (floor ((pf.rightWingW - 236) / 2))) ++ "px")
                        , style "left" "auto"
                        ]

            else
                [ style "left" "50%"
                , style "right" "auto"
                , style "transform" "translateX(-50%)"
                ]

        copyText =
            if isGameOver then
                "All balls drained. Play another round?"

            else
                "Pull the plunger to launch. Warp through TTY tunnels and hit the guarded mascot for +500 JACKPOT."

        btnText =
            if isGameOver then
                "▶ Play Again"

            else
                "▶ Start Pinball"

        kbd s =
            node "kbd" [] [ text s ]
    in
    div ([ class "pb-prompt", hidden (not visible) ] ++ posAttrs)
        [ div [ class "pb-prompt-hdr" ]
            [ span [ class "pb-prompt-title" ] [ text "PINBALL // PLAY" ]
            , div [ class "pb-hdr-actions" ]
                [ viewSfxButton model.soundEnabled
                , button
                    [ type_ "button"
                    , class "pb-icon-btn"
                    , attribute "aria-label" "Close pinball menu"
                    , onClick ExitGame
                    ]
                    [ text "×" ]
                ]
            ]
        , p [ class "pb-prompt-copy" ] [ text copyText ]
        , div [ class "pb-prompt-stats", hidden (not isGameOver) ]
            [ text ("SCORE " ++ formatScore model.score ++ "  ·  BEST " ++ formatScore model.highScore) ]
        , div [ class "pb-prompt-actions" ]
            [ button
                [ type_ "button"
                , class "pb-start-btn"
                , onClick StartGame
                ]
                [ text btnText ]
            ]
        , div [ class "pb-keys pb-keys--desktop" ]
            [ span [] [ kbd "Z", text "/", kbd "A", text "/", kbd "←", text " left" ]
            , span [] [ kbd "/", text "/", kbd "D", text "/", kbd "→", text " right" ]
            , span [] [ kbd "Space", text "/", kbd "↓", text " launch" ]
            , span [] [ kbd "Esc", text " quit" ]
            ]
        , div [ class "pb-keys pb-keys--mobile" ]
            [ span [] [ text "Hold LAUNCH button to fire ball" ]
            , span [] [ text "Touch left / right half → flippers" ]
            ]
        , div [ class "pb-prompt-mobile-lb" ]
            ([ div [ class "pb-sb-you-row" ]
                [ span [ class "pb-sb-k" ] [ text "YOUR HIGH SCORE" ]
                , strong [ class "pb-sb-you-val" ] [ text (formatScore best) ]
                ]
             , viewNudgeBanner model.showNudge
             ]
                ++ viewOptInAndForm model
                ++ [ viewBoardStatus model
                   , viewLeaderboardList model 5
                   ]
            )
        ]
