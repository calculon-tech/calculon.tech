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
import Svg
import Svg.Attributes as SA


view : Model -> Html Msg
view model =
    let
        playing =
            model.mode == Playing

        isPrompt =
            model.mode == Prompt || model.mode == Paused || model.mode == GameOver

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

        showMobileMatrixPeek =
            not model.isDesktop && not playing
    in
    div [ class stageClasses, id "pinball-stage" ]
        [ viewLeftWing model
        , viewRightWing model
        , viewMobileMatrixPeek model.livePlayers showMobileMatrixPeek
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
        , viewNudgeOverlay model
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
        , viewMatrixRackUnit model.livePlayers
        , viewScorePanel model
        , viewConsoleBlade "PS · DAEMONS" "U05–07" "pb-console-ps" psText
        ]


formatLiveCount : Int -> String
formatLiveCount count =
    String.padLeft 2 '0' (String.fromInt (max 0 count))


viewMatrixRackUnit : Int -> Html Msg
viewMatrixRackUnit livePlayers =
    let
        countText =
            formatLiveCount livePlayers

        playersLabel =
            if livePlayers == 1 then
                "PLAYER"

            else
                "PLAYERS"

        dotClass =
            if livePlayers > 0 then
                "pb-matrix-dot is-live"

            else
                "pb-matrix-dot"
    in
    section
        [ class "pb-rack-unit pb-matrix-unit"
        , attribute "aria-label" (String.fromInt livePlayers ++ " live pinball " ++ String.toLower playersLabel)
        , title "Live pinball players — click to play"
        ]
        [ span [ class "pb-rack-ear pb-rack-ear--l" ] []
        , div [ class "pb-matrix-counter" ]
            [ div [ class "pb-matrix-left" ]
                [ span [ class dotClass, attribute "aria-hidden" "true" ] []
                , span [ class "pb-matrix-digits" ] [ text countText ]
                ]
            , div [ class "pb-matrix-meta" ]
                [ span [ class "pb-matrix-tag" ] [ text "LIVE" ]
                , span [ class "pb-matrix-sub" ] [ text playersLabel ]
                ]
            ]
        , span [ class "pb-rack-ear pb-rack-ear--r" ] []
        ]


viewMobileMatrixPeek : Int -> Bool -> Html Msg
viewMobileMatrixPeek livePlayers visible =
    let
        countText =
            formatLiveCount livePlayers

        dotClass =
            if livePlayers > 0 then
                "pb-matrix-dot is-live"

            else
                "pb-matrix-dot"
    in
    button
        [ type_ "button"
        , class "pb-matrix-peek"
        , hidden (not visible)
        , attribute "aria-label" (String.fromInt livePlayers ++ " live pinball players. Tap to open pinball menu.")
        , stopPropagationOn "click" (Decode.succeed ( OpenPrompt RightSide, True ))
        ]
        [ span [ class "pb-matrix-counter pb-matrix-counter--peek" ]
            [ span [ class dotClass, attribute "aria-hidden" "true" ] []
            , span [ class "pb-matrix-digits" ] [ text countText ]
            , span [ class "pb-matrix-tag" ] [ text "LIVE" ]
            ]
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
                        , class "pb-pause-btn"
                        , hidden (not playing)
                        , title "Pause pinball (P)"
                        , attribute "aria-label" "Pause pinball"
                        , onClick PauseGame
                        ]
                        [ text "PAUSE" ]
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


viewNudgeOverlay : Model -> Html Msg
viewNudgeOverlay model =
    let
        visible =
            model.showNudge && model.mode /= Playing

        best =
            max model.highScore model.score

        trimmedInput =
            String.trim model.usernameInput
    in
    div
        [ class "pb-nudge-overlay"
        , hidden (not visible)
        , attribute "role" "dialog"
        , attribute "aria-label" "Save pinball high score"
        , stopPropagationOn "pointerdown" (Decode.succeed ( NoOp, True ))
        ]
        [ div [ class "pb-nudge-card" ]
            [ div [ class "pb-nudge-hdr" ]
                [ span [ class "pb-nudge-title" ] [ text "HIGH SCORE // SAVE" ]
                , button
                    [ type_ "button"
                    , class "pb-icon-btn"
                    , attribute "aria-label" "Dismiss save prompt"
                    , onClick DismissNudge
                    ]
                    [ text "×" ]
                ]
            , div [ class "pb-nudge-score" ] [ text (formatScore best) ]
            , p [ class "pb-nudge-copy" ] [ text "Post your score to the global leaderboard?" ]
            , case model.passkeyUser of
                Just authName ->
                    div [ class "pb-nudge-actions" ]
                        [ span [ class "pb-id-badge pb-id-badge--verified" ]
                            [ viewKeyIcon
                            , strong [ class "pb-id-name" ] [ text authName ]
                            ]
                        , button
                            [ type_ "button"
                            , class "pb-sb-submit"
                            , disabled (model.submitting || model.passkeyBusy)
                            , onClick SubmitScoreForm
                            ]
                            [ text "Save" ]
                        ]

                Nothing ->
                    div [ class "pb-id-wrap" ]
                        [ form [ class "pb-sb-form", onSubmit SubmitScoreForm ]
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
                                , disabled (model.submitting || model.passkeyBusy)
                                ]
                                [ text "Save" ]
                            ]
                        , if model.passkeySupported then
                            div [ class "pb-pk-actions" ]
                                [ if not (String.isEmpty trimmedInput) then
                                    button
                                        [ type_ "button"
                                        , class "pb-pk-btn"
                                        , disabled (model.passkeyBusy || model.submitting)
                                        , onClick PasskeyRegisterClicked
                                        ]
                                        [ text "Claim Passkey" ]

                                  else
                                    text ""
                                , button
                                    [ type_ "button"
                                    , class "pb-pk-link"
                                    , disabled (model.passkeyBusy || model.submitting)
                                    , onClick PasskeyLoginClicked
                                    ]
                                    [ text "Sign in" ]
                                ]

                          else
                            text ""
                        ]
            ]
        ]


viewOptInAndForm : Model -> List (Html Msg)
viewOptInAndForm model =
    let
        showIdentity =
            model.submitOptIn || model.passkeyUser /= Nothing

        best =
            max model.highScore model.score

        trimmedInput =
            String.trim model.usernameInput

        identityControls =
            if not showIdentity then
                []

            else
                case model.passkeyUser of
                    Just authName ->
                        [ div [ class "pb-id-wrap" ]
                            [ div [ class "pb-id-row" ]
                                [ span [ class "pb-id-badge pb-id-badge--verified", title "Verified passkey handle" ]
                                    [ viewKeyIcon
                                    , strong [ class "pb-id-name" ] [ text authName ]
                                    ]
                                , if best > 0 then
                                    button
                                        [ type_ "button"
                                        , class "pb-sb-submit"
                                        , disabled (model.submitting || model.passkeyBusy)
                                        , onClick SubmitScoreForm
                                        ]
                                        [ text "Save" ]

                                  else
                                    text ""
                                , button
                                    [ type_ "button"
                                    , class "pb-pk-link"
                                    , disabled model.passkeyBusy
                                    , onClick PasskeyLogoutClicked
                                    ]
                                    [ text "Sign out" ]
                                ]
                            ]
                        ]

                    Nothing ->
                        if not model.editingUsername && not (String.isEmpty model.username) then
                            [ div [ class "pb-id-wrap" ]
                                [ div [ class "pb-id-row" ]
                                    [ span [ class "pb-id-badge", title "Saved leaderboard handle" ]
                                        [ span [ class "pb-id-k" ] [ text "AS:" ]
                                        , strong [ class "pb-id-name" ] [ text model.username ]
                                        ]
                                    , button
                                        [ type_ "button"
                                        , class "pb-sb-submit"
                                        , disabled (model.submitting || model.passkeyBusy)
                                        , onClick SubmitScoreForm
                                        ]
                                        [ text "Save" ]
                                    , button
                                        [ type_ "button"
                                        , class "pb-pk-link"
                                        , disabled model.passkeyBusy
                                        , onClick EditUsernameClicked
                                        ]
                                        [ text "Edit" ]
                                    ]
                                , if model.passkeySupported then
                                    div [ class "pb-pk-actions" ]
                                        [ button
                                            [ type_ "button"
                                            , class "pb-pk-btn"
                                            , disabled (model.passkeyBusy || model.submitting)
                                            , onClick PasskeyRegisterClicked
                                            ]
                                            [ text "Claim Passkey" ]
                                        ]

                                  else
                                    text ""
                                ]
                            ]

                        else
                            [ div [ class "pb-id-wrap" ]
                                [ form
                                    [ class "pb-sb-form"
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
                                        , disabled (model.submitting || model.passkeyBusy)
                                        ]
                                        [ text "Save" ]
                                    , if not (String.isEmpty model.username) then
                                        button
                                            [ type_ "button"
                                            , class "pb-pk-link"
                                            , attribute "aria-label" "Cancel editing username"
                                            , disabled model.passkeyBusy
                                            , onClick CancelEditUsername
                                            ]
                                            [ text "×" ]

                                      else
                                        text ""
                                    ]
                                , if model.passkeySupported then
                                    div [ class "pb-pk-actions" ]
                                        [ if not (String.isEmpty trimmedInput) then
                                            button
                                                [ type_ "button"
                                                , class "pb-pk-btn"
                                                , disabled (model.passkeyBusy || model.submitting)
                                                , onClick PasskeyRegisterClicked
                                                ]
                                                [ text "Claim" ]

                                          else
                                            text ""
                                        , button
                                            [ type_ "button"
                                            , class "pb-pk-link"
                                            , disabled (model.passkeyBusy || model.submitting)
                                            , onClick PasskeyLoginClicked
                                            ]
                                            [ text "Sign in" ]
                                        ]

                                  else
                                    text ""
                                ]
                            ]
    in
    label [ class "pb-sb-check" ]
        [ input
            [ type_ "checkbox"
            , checked model.submitOptIn
            , onCheck OptInToggled
            ]
            []
        , span [] [ text "Submit to leaderboard" ]
        ]
        :: identityControls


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


viewKeyIcon : Html msg
viewKeyIcon =
    Svg.svg
        [ SA.class "pb-key-icon"
        , SA.viewBox "0 0 16 16"
        , SA.fill "none"
        , SA.stroke "currentColor"
        , SA.strokeWidth "1.7"
        , SA.strokeLinecap "round"
        , SA.strokeLinejoin "round"
        , attribute "aria-hidden" "true"
        ]
        [ Svg.circle [ SA.cx "5.5", SA.cy "8", SA.r "3.2" ] []
        , Svg.path [ SA.d "M8.7 8 H14.5 M12.2 8 V10.5 M14.2 8 V10" ] []
        ]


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
        , span
            ([ class "pb-lb-name" ]
                ++ (if row.verified then
                        [ title "Passkey verified" ]

                    else
                        []
                   )
            )
            ([ span [ class "pb-lb-name-text" ] [ text row.name ] ]
                ++ (if row.verified then
                        [ viewKeyIcon ]

                    else
                        []
                   )
            )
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
                , class "pb-pause-btn"
                , attribute "aria-label" "Pause pinball"
                , onClick PauseGame
                ]
                [ text "PAUSE" ]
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

        isPaused =
            model.mode == Paused

        hasSaved =
            model.savedGame /= Nothing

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

        titleText =
            if isPaused then
                "PINBALL // PAUSED"

            else
                "PINBALL // PLAY"

        copyText =
            if isPaused then
                "Game paused & saved locally. Resume anytime — even after closing this tab."

            else if isGameOver then
                "All balls drained. Play another round?"

            else if hasSaved then
                "Saved game ready. Pick up where you left off or start a fresh rack."

            else
                "Pull the plunger to launch. Warp through TTY tunnels and hit the guarded mascot for +500 JACKPOT."

        statsText =
            if isGameOver then
                Just ("SCORE " ++ formatScore model.score ++ "  ·  BEST " ++ formatScore model.highScore)

            else if isPaused then
                Just ("SAVED  ·  SCORE " ++ formatScore model.score ++ "  ·  BALL " ++ String.fromInt model.balls)

            else
                case model.savedGame of
                    Just saved ->
                        Just ("SAVED  ·  SCORE " ++ formatScore saved.score ++ "  ·  BALL " ++ String.fromInt saved.balls)

                    Nothing ->
                        Nothing

        actionButtons =
            if isPaused then
                [ button
                    [ type_ "button"
                    , class "pb-start-btn"
                    , onClick ResumeGame
                    ]
                    [ text "▶ Resume" ]
                , button
                    [ type_ "button"
                    , class "pb-secondary-btn"
                    , onClick RestartGame
                    ]
                    [ text "↺ New Game" ]
                ]

            else if isGameOver then
                [ button
                    [ type_ "button"
                    , class "pb-start-btn"
                    , onClick StartGame
                    ]
                    [ text "▶ Play Again" ]
                ]

            else if hasSaved then
                [ button
                    [ type_ "button"
                    , class "pb-start-btn"
                    , onClick ResumeGame
                    ]
                    [ text "▶ Resume Saved" ]
                , button
                    [ type_ "button"
                    , class "pb-secondary-btn"
                    , onClick RestartGame
                    ]
                    [ text "↺ New Game" ]
                ]

            else
                [ button
                    [ type_ "button"
                    , class "pb-start-btn"
                    , onClick StartGame
                    ]
                    [ text "▶ Start Pinball" ]
                ]

        kbd s =
            node "kbd" [] [ text s ]
    in
    div ([ class "pb-prompt", hidden (not visible) ] ++ posAttrs)
        [ div [ class "pb-prompt-hdr" ]
            [ span [ class "pb-prompt-title" ] [ text titleText ]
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
        , case statsText of
            Just s ->
                div [ class "pb-prompt-stats" ] [ text s ]

            Nothing ->
                text ""
        , div [ class "pb-prompt-actions" ] actionButtons
        , div [ class "pb-keys pb-keys--desktop" ]
            [ span [] [ kbd "Z", text "/", kbd "A", text "/", kbd "←", text " left" ]
            , span [] [ kbd "/", text "/", kbd "D", text "/", kbd "→", text " right" ]
            , span [] [ kbd "Space", text "/", kbd "↓", text " launch" ]
            , span [] [ kbd "P", text " pause · ", kbd "Esc", text " quit" ]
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
             ]
                ++ viewOptInAndForm model
                ++ [ viewBoardStatus model
                   , viewLeaderboardList model 5
                   ]
            )
        ]
