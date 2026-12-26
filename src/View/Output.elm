module View.Output exposing
    ( viewOutputBody
    , viewPromptPs1
    , viewScrollback
    )

import Format
    exposing
        ( isExternalUrl
        , openTargetHintList
        , safeHref
        )
import Html exposing (Html, a, button, code, div, pre, span, text)
import Html.Attributes exposing (attribute, class, href, id, rel, style, target, type_)
import Html.Events exposing (onClick)
import SiteConfig exposing (SiteMeta)
import Types
    exposing
        ( Model
        , Msg(..)
        , OutputBody(..)
        , ScrollEntry
        , hasEmail
        , modelEmail
        )


viewPromptPs1 : SiteMeta -> String -> Bool -> Html msg
viewPromptPs1 site dirText ariaHidden =
    span
        (class "prompt-ps1"
            :: (if ariaHidden then
                    [ attribute "aria-hidden" "true" ]

                else
                    []
               )
        )
        [ span [ class "prompt-user" ] [ text site.promptUser ]
        , span [ class "prompt-dim" ] [ text "@" ]
        , span [ class "prompt-host" ] [ text site.promptHost ]
        , span [ class "prompt-dim" ] [ text ":" ]
        , span [ class "prompt-dir" ] [ text dirText ]
        , span [ class "prompt-sigil" ] [ text "$" ]
        ]



-- SCROLLBACK OUTPUT VIEW


viewScrollback : Model -> Html Msg
viewScrollback model =
    div
        [ class
            (if List.isEmpty model.scrollback then
                "term-output"

             else
                "term-output has-output"
            )
        , id "term-output"
        , attribute "role" "log"
        , attribute "aria-live" "polite"
        , attribute "aria-label" "Terminal output"
        ]
        (List.map (viewScrollEntry model) model.scrollback)


viewScrollEntry : Model -> ScrollEntry -> Html Msg
viewScrollEntry model entry =
    let
        echoNodes =
            case entry.cmdText of
                Just cmdStr ->
                    [ div [ class "term-echo" ]
                        [ viewPromptPs1 model.config.site entry.promptDir False
                        , span [ class "term-echo-cmd" ] [ text cmdStr ]
                        ]
                    ]

                Nothing ->
                    []
    in
    div [ class "term-entry" ]
        (echoNodes
            ++ [ div [ class "term-block" ] (viewOutputBody model entry.id entry.body) ]
        )


viewTermLink : String -> String -> String -> Bool -> Html msg
viewTermLink labelText url cls forceExt =
    let
        safe =
            safeHref url "#"

        ext =
            forceExt || isExternalUrl safe

        extAttrs =
            if ext then
                [ target "_blank", rel "noopener noreferrer" ]

            else
                []
    in
    a ([ class cls, href safe ] ++ extAttrs) [ text labelText ]


viewInlineCopyBtn : Model -> String -> String -> Html Msg
viewInlineCopyBtn model key textVal =
    let
        copied =
            model.copiedKey == Just key
    in
    button
        [ type_ "button"
        , class
            (if copied then
                "term-inline-btn is-copied"

             else
                "term-inline-btn"
            )
        , onClick (CopyClicked key textVal)
        ]
        [ text
            (if copied then
                "Copied!"

             else
                "Copy"
            )
        ]


helpChipsForModel : Model -> List String
helpChipsForModel model =
    let
        whoisCmd =
            if String.isEmpty model.config.finger.user then
                "whois"

            else
                "whois " ++ model.config.finger.user
    in
    [ "mail"
    , whoisCmd
    , "whoami"
    , "ls"
    ]
        ++ [ "pinball"
           , "clear"
           , "reset"
           ]


viewOutputBody : Model -> Int -> OutputBody -> List (Html Msg)
viewOutputBody model entryId body =
    let
        finger =
            model.config.finger

        whoisCmd =
            if String.isEmpty finger.user then
                "whois"

            else
                "whois " ++ finger.user
    in
    case body of
        OutHelp ->
            let
                bioDesc =
                    if String.isEmpty finger.introName then
                        "bio & overview"

                    else
                        finger.introName ++ "’s bio & overview"

                rows =
                    [ ( whoisCmd, bioDesc )
                    , ( "ls [path]", "list files" )
                    , ( "cd <dir>", "change directory (~, ..)" )
                    , ( "cat <target>", "read about.txt or contact.txt" )
                    , ( "open <target>", "open " ++ openTargetHintList model.config )
                    , ( "git status", "show workspace status" )
                    , ( "mail [-s subject]", "launch email client with optional subject" )
                    , ( "contact", "contact details and social links" )
                    , ( "whoami", "show your session & browser environment" )
                    , ( "pinball", "launch text-bouncing pinball game" )
                    , ( "clear / reset", "clear full terminal screen (Ctrl+L) or reset initial view" )
                    , ( "exit", "unfocus terminal prompt (Esc)" )
                    ]
            in
            [ div [ class "term-help-list" ]
                (List.concatMap
                    (\( c, d ) ->
                        [ span [ class "term-help-cmd" ] [ text c ]
                        , span [ class "term-muted" ] [ text d ]
                        ]
                    )
                    rows
                )
            , div [ class "term-chips" ]
                (List.map
                    (\chipCmd ->
                        button
                            [ type_ "button"
                            , class "term-chip"
                            , onClick (RunChipCommand chipCmd)
                            ]
                            [ text chipCmd ]
                    )
                    (helpChipsForModel model)
                )
            ]

        OutBio ->
            [ div [ class "term-line" ] [ text (SiteConfig.fingerIntroPlain finger) ] ]

        OutWhoami ->
            [ div [ class "term-line" ] [ text model.visitorInfo ]
            , div [ class "term-line term-muted" ]
                [ text ("tip: try '" ++ whoisCmd ++ "' for bio, 'open blog' for the blog, or 'cat contact.txt' to say hi.") ]
            ]

        OutPinball ->
            [ div [ class "term-line term-muted" ]
                [ text "pinballd: deploying paddles — bounce the ball off the text on screen (Esc or × to exit)" ]
            ]

        OutPwd pathStr ->
            [ div [ class "term-line" ] [ text pathStr ] ]

        OutContact showAutoCopied ->
            let
                copyKey =
                    "contact-" ++ String.fromInt entryId

                emailAddr =
                    modelEmail model

                emailRows =
                    if hasEmail model.config then
                        [ div [ class "term-line" ]
                            ([ span [ class "term-muted" ] [ text "email:" ]
                             , viewTermLink emailAddr ("mailto:" ++ emailAddr) "term-link" False
                             , viewInlineCopyBtn model copyKey emailAddr
                             ]
                                ++ (if showAutoCopied then
                                        [ span [ class "term-accent" ] [ text "(copied to clipboard)" ] ]

                                    else
                                        []
                                   )
                            )
                        ]

                    else
                        []

                linkItems =
                    model.config.contact.links
                        |> List.indexedMap
                            (\i link ->
                                if i == 0 then
                                    [ viewTermLink link.label link.url "term-link" True ]

                                else
                                    [ span [ class "term-muted" ] [ text "·" ]
                                    , viewTermLink link.label link.url "term-link" True
                                    ]
                            )
                        |> List.concat

                linkRows =
                    if List.isEmpty linkItems then
                        []

                    else
                        [ div [ class "term-line" ]
                            (span [ class "term-muted" ] [ text "links:" ] :: linkItems)
                        ]
            in
            if List.isEmpty emailRows && List.isEmpty linkRows then
                [ div [ class "term-line term-muted" ] [ text "No contact details configured." ] ]

            else
                emailRows ++ linkRows

        OutLsHome ->
            [ div [ class "term-line" ]
                [ span [ class "term-muted" ] [ text "about.txt" ]
                , span [ class "term-muted" ] [ text "contact.txt" ]
                ]
            ]

        OutLsSingleFile fileName ->
            [ div [ class "term-line" ]
                [ span [ class "term-strong" ] [ text fileName ] ]
            ]

        OutAsciiCat ->
            [ pre [ class "term-ascii" ] [ text " /\\_/\\\n( o.o )\n > ^ <" ]
            , div [ class "term-line term-muted" ] [ text "try: cat about.txt or cat contact.txt" ]
            ]

        OutOpen labelText url displayText ->
            [ div [ class "term-line" ]
                [ span [ class "term-muted" ] [ text ("Opening " ++ labelText ++ " →") ]
                , viewTermLink displayText url "term-link" (isExternalUrl url)
                ]
            ]

        OutGitHelp ->
            [ div [ class "term-line" ] [ text "git status" ] ]

        OutGitStatus ->
            let
                repoCountPart =
                    case model.totalRepos of
                        Just total ->
                            if total > 0 then
                                [ String.fromInt total ++ " public repos" ]

                            else
                                []

                        Nothing ->
                            []

                parts =
                    [ "On branch main"
                    ]
                        ++ repoCountPart
                        ++ [ "working tree cozy" ]
            in
            [ div [ class "term-line" ] [ text (String.join " · " parts) ] ]

        OutCompletions matches ->
            [ div [ class "term-line term-muted" ] [ text (String.join "  " matches) ] ]

        OutError errText ->
            [ div [ class "term-line term-error" ] [ text errText ] ]
