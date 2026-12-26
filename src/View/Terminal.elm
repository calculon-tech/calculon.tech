module View.Terminal exposing (viewViewport)

import Format
    exposing
        ( formatStatParts
        , isExternalUrl
        , projectSlugHints
        , safeAvatarUrl
        , safeHref
        )
import Html exposing (Attribute, Html, a, article, button, code, div, footer, form, h1, h2, header, input, label, main_, nav, node, p, section, span, strong, text)
import Html.Attributes as Attr exposing (attribute, autocomplete, class, href, id, maxlength, name, placeholder, rel, spellcheck, style, target, title, type_, value)
import Html.Events exposing (onBlur, onClick, onFocus, onInput, onSubmit, preventDefaultOn)
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Pinball
import SiteConfig
    exposing
        ( AvatarConfig(..)
        , ContactLink
        , SiteMeta
        )
import Svg exposing (line, path, polyline, rect, svg)
import Svg.Attributes as SA
import Terminal.Command exposing (evalStartupOutput)
import Terminal.Vfs exposing (cwdPromptDir)
import Types
    exposing
        ( BootState(..)
        , LangStat
        , Model
        , Msg(..)
        , Project
        , hasEmail
        , maxInputLen
        , modelEmail
        , normalizedStartupCommands
        )
import View.Output exposing (viewOutputBody, viewPromptPs1, viewScrollback)


viewViewport : Model -> Html Msg
viewViewport model =
    div [ class "term-home", id "term-viewport" ]
        [ Html.map PinballMsg (Pinball.view model.pinball)
        , main_
            [ class
                (if model.isCleared then
                    "term-session is-cleared"

                 else
                    "term-session"
                )
            , id "term-session"
            , attribute "aria-label" model.config.site.brand
            ]
            [ viewInitStream model
            , viewScrollback model
            , if model.bootState == BootDone then
                viewPromptRow model

              else
                text ""
            ]
        , viewStatusBar model.config.site
        ]


viewStatusBar : SiteMeta -> Html msg
viewStatusBar site =
    let
        brandText =
            if String.isEmpty site.author then
                site.brand

            else if String.isEmpty site.brand then
                site.author

            else
                site.brand ++ " \u{00B7} " ++ site.author

        linkNodes =
            site.statusLinks
                |> List.indexedMap
                    (\idx link ->
                        let
                            safe =
                                safeHref link.url "#"

                            extAttrs =
                                if isExternalUrl safe then
                                    [ target "_blank", rel "noopener noreferrer" ]

                                else
                                    []

                            anchor =
                                a ([ href safe ] ++ extAttrs) [ text link.label ]
                        in
                        if idx == 0 then
                            [ anchor ]

                        else
                            [ span [ class "sep", attribute "aria-hidden" "true" ] [ text "\u{00B7}" ]
                            , anchor
                            ]
                    )
                |> List.concat
    in
    footer [ class "site-footer tui-statusbar", id "tui-statusbar" ]
        [ div [ class "statusbar-inner" ]
            [ span [ class "footer-brand" ] [ text brandText ]
            , nav [ class "footer-links", attribute "aria-label" "Footer" ] linkNodes
            ]
        ]


viewInitStream : Model -> Html Msg
viewInitStream model =
    let
        commands =
            normalizedStartupCommands model.config

        sections =
            case model.bootState of
                BootDone ->
                    List.indexedMap (viewStartupCommand model) commands

                BootTyping { cmdIndex, charCount } ->
                    let
                        completed =
                            commands
                                |> List.take cmdIndex
                                |> List.indexedMap (viewStartupCommand model)

                        typing =
                            commands
                                |> List.drop cmdIndex
                                |> List.head
                                |> Maybe.map (\cmd -> [ viewTypingStartupCommand model (String.left charCount cmd) ])
                                |> Maybe.withDefault []
                    in
                    completed ++ typing

                BootPauseBeforePrint { cmdIndex } ->
                    let
                        completed =
                            commands
                                |> List.take cmdIndex
                                |> List.indexedMap (viewStartupCommand model)

                        typing =
                            commands
                                |> List.drop cmdIndex
                                |> List.head
                                |> Maybe.map (\cmd -> [ viewTypingStartupCommand model cmd ])
                                |> Maybe.withDefault []
                    in
                    completed ++ typing

                BootPauseBeforeNext { completedCount } ->
                    commands
                        |> List.take completedCount
                        |> List.indexedMap (viewStartupCommand model)
    in
    div
        [ class "term-init"
        , id "term-init"
        , Attr.hidden model.isCleared
        ]
        sections


viewTypingStartupCommand : Model -> String -> Html msg
viewTypingStartupCommand model typedText =
    section [ class "term-section term-section-typing", attribute "aria-hidden" "true" ]
        [ div [ class "cmd-line" ]
            [ viewPromptPs1 model.config.site "~" False
            , span [ class "cmd-text" ]
                [ text typedText
                , span [ class "boot-cursor", attribute "aria-hidden" "true" ] []
                ]
            ]
        ]


viewStartupCommand : Model -> Int -> String -> Html Msg
viewStartupCommand model idx trimmed =
    let
        tokens =
            String.words trimmed

        cmd =
            tokens
                |> List.head
                |> Maybe.withDefault ""
                |> String.toLower

        args =
            List.drop 1 tokens

        argStr =
            String.join " " args

        argLower =
            String.toLower argStr
    in
    if cmd == "finger" || cmd == "whois" then
        viewHeroSection model trimmed

    else if (cmd == "ls" && (argLower == "projects" || argLower == "projects/")) || cmd == "projects" then
        viewProjectsSection model trimmed

    else if (cmd == "cat" && (argLower == "contact.txt" || argLower == "contact")) || cmd == "contact" then
        viewContactSection model trimmed

    else
        let
            body =
                evalStartupOutput model cmd args argStr
        in
        section [ class "term-section" ]
            [ div [ class "cmd-line" ]
                [ viewPromptPs1 model.config.site "~" False
                , span [ class "cmd-text" ] [ text trimmed ]
                ]
            , div [ class "term-block" ] (viewOutputBody model (-1 - idx) body)
            ]


viewHeroSection : Model -> String -> Html Msg
viewHeroSection model cmdText =
    let
        finger =
            model.config.finger

        ( heroClass, avatarNodes ) =
            case finger.avatar of
                NoAvatar ->
                    ( "hero no-avatar", [] )

                InlineSvgAvatar { svg, alt } ->
                    ( "hero"
                    , [ button
                            [ type_ "button"
                            , class "mascot-btn"
                            , attribute "aria-label" alt
                            ]
                            [ node "mascot-avatar"
                                [ Attr.property "svgMarkup" (Encode.string svg) ]
                                []
                            ]
                      ]
                    )

                ImageAvatar { url, alt } ->
                    let
                        safeUrl =
                            safeAvatarUrl url
                    in
                    if String.isEmpty safeUrl then
                        ( "hero no-avatar", [] )

                    else
                        ( "hero"
                        , [ button
                                [ type_ "button"
                                , class "mascot-btn"
                                , attribute "aria-label" alt
                                ]
                                [ node "mascot-avatar"
                                    [ attribute "src" safeUrl
                                    , attribute "alt" alt
                                    ]
                                    []
                                ]
                          ]
                        )

        badgeNodes =
            if String.isEmpty finger.badge then
                []

            else
                [ span [ class "workshop-status" ]
                    [ span [ class "status-lamp", attribute "aria-hidden" "true" ] []
                    , span [] [ text finger.badge ]
                    ]
                ]

        introNodes =
            (if String.isEmpty finger.introPrefix then
                []

             else
                [ text finger.introPrefix ]
            )
                ++ (if String.isEmpty finger.introName then
                        []

                    else
                        [ strong [] [ text finger.introName ] ]
                   )
                ++ (if String.isEmpty finger.introSuffix then
                        []

                    else
                        [ text finger.introSuffix ]
                   )
    in
    section [ class "term-section hero-section", attribute "aria-label" "Introduction" ]
        [ div [ class "cmd-line", attribute "aria-hidden" "true" ]
            [ viewPromptPs1 model.config.site "~" False
            , span [ class "cmd-text" ] [ text cmdText ]
            ]
        , header [ class heroClass ]
            (avatarNodes
                ++ [ div [ class "hero-copy" ]
                        [ div [ class "hero-title-row" ]
                            (h1 [] [ text finger.heading ] :: badgeNodes)
                        , p [ class "hero-intro" ] introNodes
                        ]
                   ]
            )
        ]


viewProjectsSection : Model -> String -> Html Msg
viewProjectsSection model cmdText =
    let
        browseLabel =
            case model.totalRepos of
                Just total ->
                    if total > 0 then
                        "Browse all " ++ String.fromInt total ++ " repos \u{2192}"

                    else
                        "Browse all repos \u{2192}"

                Nothing ->
                    "Browse all repos \u{2192}"

        browseNodes =
            if String.isEmpty model.config.site.allReposUrl then
                []

            else
                let
                    safe =
                        safeHref model.config.site.allReposUrl "#"

                    extAttrs =
                        if isExternalUrl safe then
                            [ target "_blank", rel "noopener noreferrer" ]

                        else
                            []
                in
                [ a ([ class "browse-link", id "browse-repos", href safe ] ++ extAttrs)
                    [ text browseLabel ]
                ]
    in
    section [ class "term-section", attribute "aria-labelledby" "projects-heading" ]
        [ div [ class "section-head" ]
            (h2 [ id "projects-heading", class "cmd-line" ]
                [ viewPromptPs1 model.config.site "~" True
                , span [ class "cmd-text" ] [ text cmdText ]
                ]
                :: browseNodes
            )
        , div [ class "projects-grid", id "projects-grid", attribute "data-api-base" model.config.site.forgeApiBase ]
            (List.map (viewProjectCard model.nowMs) model.projects)
        ]


viewProjectCard : Int -> Project -> Html Msg
viewProjectCard nowMs proj =
    let
        primaryUrl =
            if String.isEmpty proj.url then
                proj.repoUrl

            else
                safeHref proj.url proj.repoUrl

        ext =
            isExternalUrl primaryUrl

        extAttrs =
            if ext then
                [ target "_blank", rel "noopener noreferrer" ]

            else
                []

        repoExtAttrs =
            if isExternalUrl proj.repoUrl then
                [ target "_blank", rel "noopener noreferrer" ]

            else
                []

        ctaText =
            proj.cta
                ++ (if ext then
                        " \u{2197}"

                    else
                        " \u{2192}"
                   )
    in
    article [ class "project-card", attribute "data-repo" proj.repo ]
        [ div [ class "card-top" ]
            [ div [ class "card-heading" ]
                [ a ([ class "card-title", href primaryUrl ] ++ extAttrs) [ text proj.title ]
                , a ([ class "card-repo", href proj.repoUrl ] ++ repoExtAttrs) [ text proj.repo ]
                ]
            , a ([ class "card-cta", href primaryUrl ] ++ extAttrs) [ text ctaText ]
            ]
        , p [ class "card-desc" ] [ text proj.description ]
        , div [ class "card-foot" ]
            [ viewLangBar proj.languages
            , div [ class "card-meta" ]
                [ viewCardLangList proj.languages
                , viewCardStats nowMs proj
                ]
            ]
        ]


viewLangBar : List LangStat -> Html msg
viewLangBar langs =
    let
        total =
            List.foldl (\item acc -> acc + item.bytes) 0 langs

        visible =
            if total <= 0 then
                []

            else
                let
                    filtered =
                        langs
                            |> List.filter (\item -> (toFloat item.bytes / toFloat total) >= 0.02)
                            |> List.take 5
                in
                if List.isEmpty filtered then
                    List.take 1 langs

                else
                    filtered

        visibleTotal =
            List.foldl (\item acc -> acc + item.bytes) 0 visible
    in
    div [ class "lang-bar", attribute "aria-hidden" "true" ]
        (if visibleTotal <= 0 then
            []

         else
            List.map
                (\item ->
                    let
                        widthPct =
                            String.fromFloat (toFloat (round ((toFloat item.bytes / toFloat visibleTotal) * 10000)) / 100) ++ "%"

                        segTitle =
                            if item.pct > 0 then
                                item.name ++ " " ++ String.fromInt item.pct ++ "%"

                            else
                                item.name
                    in
                    span
                        [ class "lang-seg"
                        , style "width" widthPct
                        , style "background" item.color
                        , title segTitle
                        ]
                        []
                )
                visible
        )


viewCardLangList : List LangStat -> Html msg
viewCardLangList langs =
    let
        topTwo =
            langs
                |> List.take 2
                |> List.indexedMap Tuple.pair
                |> List.filter (\( idx, item ) -> idx == 0 || item.pct >= 5)
                |> List.map Tuple.second
    in
    div [ class "lang-list" ]
        (List.map
            (\item ->
                let
                    lbl =
                        if item.pct > 0 then
                            item.name ++ " " ++ String.fromInt item.pct ++ "%"

                        else
                            item.name
                in
                span [ class "lang-item" ]
                    [ span [ class "lang-dot", style "background" item.color ] []
                    , text lbl
                    ]
            )
            topTwo
        )


viewCardStats : Int -> Project -> Html msg
viewCardStats nowMs proj =
    let
        parts =
            formatStatParts nowMs proj
    in
    div [ class "repo-stats" ]
        (parts
            |> List.indexedMap
                (\i part ->
                    if i == 0 then
                        [ span [] [ text part ] ]

                    else
                        [ span [ class "stat-sep" ] [ text "\u{00B7}" ]
                        , span [] [ text part ]
                        ]
                )
            |> List.concat
        )


viewContactSection : Model -> String -> Html Msg
viewContactSection model cmdText =
    let
        contact =
            model.config.contact

        isCopied =
            model.copiedKey == Just "hero-email"

        emailAddr =
            modelEmail model

        leadNodes =
            if String.isEmpty contact.blurb then
                []

            else
                [ p [ class "contact-lead" ] [ text contact.blurb ] ]

        emailGroupNodes =
            if hasEmail model.config then
                [ div [ class "email-group" ]
                    [ a
                        [ id "contact-email"
                        , class "email-pill"
                        , href ("mailto:" ++ emailAddr)
                        , attribute "data-u" contact.emailUser
                        , attribute "data-d" contact.emailDomain
                        ]
                        [ viewMailIcon
                        , span [ class "email-text" ] [ text emailAddr ]
                        ]
                    , button
                        [ type_ "button"
                        , id "copy-email"
                        , class
                            (if isCopied then
                                "copy-btn is-copied"

                             else
                                "copy-btn"
                            )
                        , attribute "aria-live" "polite"
                        , onClick (CopyClicked "hero-email" emailAddr)
                        ]
                        [ viewCopyIcon
                        , span [ class "copy-label" ]
                            [ text
                                (if isCopied then
                                    "Copied!"

                                 else
                                    "Copy"
                                )
                            ]
                        ]
                    ]
                ]

            else
                []

        linkNavNodes =
            if List.isEmpty contact.links then
                []

            else
                [ nav [ class "elsewhere", attribute "aria-label" "Elsewhere" ]
                    (List.map viewContactExtLink contact.links)
                ]
    in
    section [ class "term-section", attribute "aria-labelledby" "contact-heading" ]
        [ h2 [ id "contact-heading", class "cmd-line" ]
            [ viewPromptPs1 model.config.site "~" True
            , span [ class "cmd-text" ] [ text cmdText ]
            ]
        , div [ class "contact-card" ]
            (leadNodes
                ++ [ div [ class "contact-row" ] (emailGroupNodes ++ linkNavNodes)
                   , viewNewsletterForm
                   ]
            )
        ]


viewNewsletterForm : Html msg
viewNewsletterForm =
    form
        [ class "contact-newsletter"
        , Attr.action "https://listmonk.calculon.tech/api/site-subscription"
        , Attr.method "post"
        , attribute "data-site-signup" ""
        , attribute "aria-label" "Mailing list signup"
        ]
        [ label [ class "contact-newsletter-label", Attr.for "calculon-newsletter-email" ]
            [ text "Mailing list" ]
        , div [ class "contact-newsletter-row" ]
            [ input
                [ id "calculon-newsletter-email"
                , class "contact-newsletter-input"
                , type_ "email"
                , name "email"
                , attribute "autocomplete" "email"
                , Attr.required True
                , placeholder "you@example.com"
                ]
                []
            , button
                [ type_ "submit"
                , class "copy-btn contact-newsletter-submit"
                , Attr.disabled True
                ]
                [ text "Subscribe" ]
            ]
        , div [ class "contact-newsletter-feedback", attribute "data-signup-challenge" "" ] []
        , p
            [ class "contact-newsletter-feedback"
            , attribute "data-signup-status" ""
            , attribute "role" "status"
            , attribute "aria-live" "polite"
            ]
            []
        ]


viewContactExtLink : ContactLink -> Html msg
viewContactExtLink link =
    a
        [ class "ext-link"
        , href (safeHref link.url "#")
        , target "_blank"
        , rel "noopener noreferrer"
        ]
        [ viewLinkIcon link.id
        , span [] [ text link.label ]
        ]


viewLinkIcon : String -> Html msg
viewLinkIcon linkId =
    case String.toLower linkId of
        "blog" ->
            viewBlogIcon

        "github" ->
            viewGithubIcon

        "linkedin" ->
            viewLinkedinIcon

        _ ->
            viewGenericLinkIcon


viewMailIcon : Html msg
viewMailIcon =
    svg
        [ SA.viewBox "0 0 24 24"
        , SA.fill "none"
        , SA.stroke "currentColor"
        , SA.strokeWidth "2"
        , SA.strokeLinecap "round"
        , SA.strokeLinejoin "round"
        , attribute "aria-hidden" "true"
        ]
        [ rect [ SA.x "2", SA.y "4", SA.width "20", SA.height "16", SA.rx "2" ] []
        , path [ SA.d "m22 7-8.97 5.7a1.94 1.94 0 0 1-2.06 0L2 7" ] []
        ]


viewCopyIcon : Html msg
viewCopyIcon =
    svg
        [ SA.viewBox "0 0 24 24"
        , SA.fill "none"
        , SA.stroke "currentColor"
        , SA.strokeWidth "2"
        , SA.strokeLinecap "round"
        , SA.strokeLinejoin "round"
        , attribute "aria-hidden" "true"
        ]
        [ rect [ SA.x "9", SA.y "9", SA.width "13", SA.height "13", SA.rx "2" ] []
        , path [ SA.d "M5 15H4a2 2 0 0 1-2-2V4a2 2 0 0 1 2-2h9a2 2 0 0 1 2 2v1" ] []
        ]


viewBlogIcon : Html msg
viewBlogIcon =
    svg
        [ SA.viewBox "0 0 24 24"
        , SA.fill "none"
        , SA.stroke "currentColor"
        , SA.strokeWidth "2"
        , SA.strokeLinecap "round"
        , SA.strokeLinejoin "round"
        , attribute "aria-hidden" "true"
        ]
        [ path [ SA.d "M12 20h9" ] []
        , path [ SA.d "M16.5 3.5a2.121 2.121 0 0 1 3 3L7 19l-4 1 1-4L16.5 3.5z" ] []
        ]


viewGithubIcon : Html msg
viewGithubIcon =
    svg
        [ SA.viewBox "0 0 24 24"
        , SA.fill "currentColor"
        , attribute "aria-hidden" "true"
        ]
        [ path [ SA.d "M12 0C5.37 0 0 5.37 0 12c0 5.31 3.435 9.795 8.205 11.385.6.105.825-.255.825-.57 0-.285-.015-1.23-.015-2.235-3.015.555-3.795-.735-4.035-1.41-.135-.345-.72-1.41-1.23-1.695-.42-.225-1.02-.78-.015-.795.945-.015 1.62.87 1.845 1.23 1.08 1.815 2.805 1.305 3.495.99.105-.78.42-1.305.765-1.605-2.67-.3-5.46-1.335-5.46-5.925 0-1.305.465-2.385 1.23-3.225-.12-.3-.54-1.53.12-3.18 0 0 1.005-.315 3.3 1.23.96-.27 1.98-.405 3-.405s2.04.135 3 .405c2.295-1.56 3.3-1.23 3.3-1.23.66 1.65.24 2.88.12 3.18.765.84 1.23 1.905 1.23 3.225 0 4.605-2.805 5.625-5.475 5.925.435.375.81 1.095.81 2.22 0 1.605-.015 2.895-.015 3.3 0 .315.225.69.825.57A12.02 12.02 0 0 0 24 12c0-6.63-5.37-12-12-12z" ] []
        ]


viewLinkedinIcon : Html msg
viewLinkedinIcon =
    svg
        [ SA.viewBox "0 0 24 24"
        , SA.fill "currentColor"
        , attribute "aria-hidden" "true"
        ]
        [ path [ SA.d "M20.447 20.452h-3.554v-5.569c0-1.328-.027-3.037-1.852-3.037-1.853 0-2.136 1.445-2.136 2.939v5.667H9.351V9h3.414v1.561h.046c.477-.9 1.637-1.85 3.37-1.85 3.601 0 4.267 2.37 4.267 5.455v6.286zM5.337 7.433a2.062 2.062 0 0 1-2.063-2.065 2.064 2.064 0 1 1 2.063 2.065zm1.782 13.019H3.555V9h3.564v11.452zM22.225 0H1.771C.792 0 0 .774 0 1.729v20.542C0 23.227.792 24 1.771 24h20.451C23.2 24 24 23.227 24 22.271V1.729C24 .774 23.2 0 22.222 0h.003z" ] []
        ]


viewGenericLinkIcon : Html msg
viewGenericLinkIcon =
    svg
        [ SA.viewBox "0 0 24 24"
        , SA.fill "none"
        , SA.stroke "currentColor"
        , SA.strokeWidth "2"
        , SA.strokeLinecap "round"
        , SA.strokeLinejoin "round"
        , attribute "aria-hidden" "true"
        ]
        [ path [ SA.d "M18 13v6a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2V8a2 2 0 0 1 2-2h6" ] []
        , polyline [ SA.points "15 3 21 3 21 9" ] []
        , line [ SA.x1 "10", SA.y1 "14", SA.x2 "21", SA.y2 "3" ] []
        ]



-- PROMPT INPUT VIEW


placeholderForModel : Model -> String
placeholderForModel model =
    if model.isCleared then
        "screen cleared. type 'reset' to restore, or 'help'"

    else if model.isFocused then
        let
            whoisCmd =
                if String.isEmpty model.config.finger.user then
                    "whois"

                else
                    "whois " ++ model.config.finger.user

            projectExamples =
                if List.isEmpty model.projects then
                    []

                else
                    let
                        ( _, secondSlug, lastSlug ) =
                            projectSlugHints model.projects
                    in
                    [ "ls " ++ lastSlug
                    , "cd projects"
                    , "cat " ++ secondSlug
                    ]
        in
        "try: "
            ++ String.join ", "
                ([ "mail"
                 , "help"
                 , whoisCmd
                 , "whoami"
                 , "ls"
                 ]
                    ++ projectExamples
                    ++ [ "clear"
                       , "reset"
                       ]
                )

    else
        "type 'mail' to send a message, or 'help'\u{2026}"


keyDecoder : Decoder ( Msg, Bool )
keyDecoder =
    Decode.map4
        (\key ctrl meta alt ->
            let
                isCtrlL =
                    ctrl && not meta && not alt && String.toLower key == "l"

                intercept =
                    isCtrlL
                        || key == "Tab"
                        || key == "Escape"
                        || key == "ArrowUp"
                        || key == "ArrowDown"
            in
            ( KeyPressed key isCtrlL, intercept )
        )
        (Decode.field "key" Decode.string)
        (Decode.oneOf [ Decode.field "ctrlKey" Decode.bool, Decode.succeed False ])
        (Decode.oneOf [ Decode.field "metaKey" Decode.bool, Decode.succeed False ])
        (Decode.oneOf [ Decode.field "altKey" Decode.bool, Decode.succeed False ])


onKeyDownIntercept : Attribute Msg
onKeyDownIntercept =
    preventDefaultOn "keydown" keyDecoder


viewPromptRow : Model -> Html Msg
viewPromptRow model =
    let
        site =
            model.config.site

        rowClasses =
            String.join " "
                (List.filter (\s -> not (String.isEmpty s))
                    [ "term-prompt-row"
                    , if model.isFocused then
                        "is-focused"

                      else
                        ""
                    , if not (String.isEmpty model.input) then
                        "has-value"

                      else
                        ""
                    ]
                )
    in
    form
        [ class rowClasses
        , id "term-prompt-row"
        , autocomplete False
        , onSubmit FormSubmitted
        , onClick PromptRowClicked
        ]
        [ label [ class "term-prompt", Attr.for "term-input" ]
            [ span [ class "prompt-user" ] [ text site.promptUser ]
            , span [ class "prompt-dim" ] [ text "@" ]
            , span [ class "prompt-host" ] [ text site.promptHost ]
            , span [ class "prompt-dim" ] [ text ":" ]
            , span [ class "prompt-dir" ] [ text (cwdPromptDir model.cwd) ]
            , span [ class "prompt-sigil" ] [ text "$" ]
            ]
        , div [ class "term-input-wrap" ]
            [ span [ class "term-cursor", attribute "aria-hidden" "true" ] []
            , input
                [ id "term-input"
                , class "term-input"
                , type_ "text"
                , name "cmd"
                , maxlength maxInputLen
                , value model.input
                , spellcheck False
                , attribute "autocapitalize" "none"
                , autocomplete False
                , attribute "autocorrect" "off"
                , attribute "aria-label" "Terminal command input"
                , placeholder (placeholderForModel model)
                , onInput InputChanged
                , onFocus InputFocused
                , onBlur InputBlurred
                , onKeyDownIntercept
                ]
                []
            ]
        ]
