module View.Output exposing
    ( viewOutputBody
    , viewPromptPs1
    , viewScrollback
    )

import Format
    exposing
        ( formatStatParts
        , isExternalUrl
        , openTargetHintList
        , projectSlugHints
        , relativeTime
        , safeHref
        )
import Html exposing (Html, a, button, code, div, pre, span, text)
import Html.Attributes exposing (attribute, class, href, id, rel, style, target, type_)
import Html.Events exposing (onClick)
import SiteConfig exposing (SiteMeta)
import Terminal.Vfs exposing (findProjectByName)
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

        projectChips =
            if List.isEmpty model.projects then
                []

            else
                let
                    ( firstSlug, secondSlug, lastSlug ) =
                        projectSlugHints model.projects
                in
                [ "ls " ++ lastSlug
                , "cd projects/" ++ firstSlug
                , "cat " ++ secondSlug
                , "git log " ++ firstSlug
                ]
    in
    [ "mail"
    , whoisCmd
    , "whoami"
    , "ls"
    ]
        ++ projectChips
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

        ( _, secondSlug, lastSlug ) =
            projectSlugHints model.projects
    in
    case body of
        OutHelp ->
            let
                bioDesc =
                    if String.isEmpty finger.introName then
                        "bio & overview"

                    else
                        finger.introName ++ "\u{2019}s bio & overview"

                lsExample =
                    if List.isEmpty model.projects then
                        "list files and projects/"

                    else
                        "list files, projects/, or inspect a project (e.g. ls " ++ lastSlug ++ ")"

                cdExample =
                    if List.isEmpty model.projects then
                        "change directory (~, projects, ..)"

                    else
                        "change directory (~, projects, projects/" ++ lastSlug ++ ", ..)"

                rows =
                    [ ( whoisCmd, bioDesc )
                    , ( "ls [path]", lsExample )
                    , ( "cd <dir>", cdExample )
                    , ( "cat <target>", "inspect a project, README.md, about.txt, or contact.txt" )
                    , ( "open <target>", "open " ++ openTargetHintList model.config )
                    , ( "git <subcmd>", "repo link, git log <proj>, git clone <proj>, git status" )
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
                [ text ("tip: try '" ++ whoisCmd ++ "' for bio, 'ls projects' for work, or 'cat contact.txt' to say hi.") ]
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
                                    [ span [ class "term-muted" ] [ text "\u{00B7}" ]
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
                , span [ class "term-strong" ] [ text "projects/" ]
                ]
            ]
                ++ viewProjectListRows model

        OutLsProjects ->
            viewProjectListRows model

        OutLsSingleFile fileName ->
            [ div [ class "term-line" ]
                [ span [ class "term-strong" ] [ text fileName ] ]
            ]

        OutProjectDetail currentProj showReadme ->
            let
                -- Look up latest hydrated project state from model.projects.
                proj =
                    findProjectByName model.projects currentProj.slug
                        |> Maybe.withDefault currentProj

                stats =
                    formatStatParts model.nowMs proj

                langBadges =
                    proj.languages
                        |> List.filter (\item -> item.pct == 0 || item.pct >= 1)
                        |> List.map
                            (\item ->
                                span [ class "lang-item" ]
                                    [ span [ class "lang-dot", style "background" item.color ] []
                                    , text
                                        (if item.pct > 0 then
                                            item.name ++ " " ++ String.fromInt item.pct ++ "%"

                                         else
                                            item.name
                                        )
                                    ]
                            )

                linkNodes =
                    if String.isEmpty proj.url then
                        [ viewTermLink "Source \u{2192}" proj.repoUrl "term-link" False ]

                    else
                        [ viewTermLink (proj.cta ++ " \u{2197}") proj.url "term-link" True
                        , span [ class "term-muted" ] [ text "\u{00B7}" ]
                        , viewTermLink "Source \u{2192}" proj.repoUrl "term-link" False
                        ]
            in
            [ div [ class "term-line" ]
                ([ span [ class "term-strong" ] [ text proj.title ]
                 , span [ class "term-muted" ] [ text proj.repo ]
                 ]
                    ++ (if showReadme then
                            [ code [ class "term-code" ] [ text "README.md" ] ]

                        else
                            []
                       )
                )
            , div [ class "term-line" ] [ text proj.description ]
            ]
                ++ (if showReadme && not (String.isEmpty proj.readmeSummary) && proj.readmeSummary /= proj.description then
                        [ div [ class "term-line term-muted" ] [ text proj.readmeSummary ] ]

                    else
                        []
                   )
                ++ (if List.isEmpty langBadges then
                        []

                    else
                        [ div [ class "term-line" ] langBadges ]
                   )
                ++ (if List.isEmpty stats then
                        []

                    else
                        [ div [ class "term-line term-muted" ] [ text (String.join " \u{00B7} " stats) ] ]
                   )
                ++ [ div [ class "term-line" ] linkNodes ]

        OutAsciiCat ->
            let
                tipText =
                    if List.isEmpty model.projects then
                        "try: cat about.txt or cat contact.txt"

                    else
                        "try: cat " ++ secondSlug ++ ", cat projects/" ++ lastSlug ++ "/README.md, cat about.txt, or cat contact.txt"
            in
            [ pre [ class "term-ascii" ] [ text " /\\_/\\\n( o.o )\n > ^ <" ]
            , div [ class "term-line term-muted" ] [ text tipText ]
            ]

        OutOpen labelText url displayText ->
            [ div [ class "term-line" ]
                [ span [ class "term-muted" ] [ text ("Opening " ++ labelText ++ " \u{2192}") ]
                , viewTermLink displayText url "term-link" (isExternalUrl url)
                ]
            ]

        OutGitHelp ->
            let
                rows =
                    [ ( "git <project>", "open project repository" )
                    , ( "git log [project]", "show last 3 commits live" )
                    , ( "git clone <project>", "print clone command with copy button" )
                    , ( "git status", "show workspace status" )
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
            ]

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
                    , String.fromInt (List.length model.projects) ++ " featured projects"
                    ]
                        ++ repoCountPart
                        ++ [ "working tree cozy" ]
            in
            [ div [ class "term-line" ] [ text (String.join " \u{00B7} " parts) ] ]

        OutGitClone proj ->
            let
                cloneStr =
                    "git clone " ++ proj.cloneUrl

                copyKey =
                    "clone-" ++ String.fromInt entryId
            in
            [ div [ class "term-line" ]
                [ code [ class "term-code" ] [ text cloneStr ]
                , viewInlineCopyBtn model copyKey cloneStr
                , viewTermLink "Repo \u{2192}" proj.repoUrl "term-link" False
                ]
            ]

        OutGitLogLoading repo ->
            [ div [ class "term-line term-muted" ] [ text ("fetching recent commits for " ++ repo ++ "\u{2026}") ] ]

        OutGitLogLoaded repo commits ->
            if List.isEmpty commits then
                [ div [ class "term-line term-muted" ] [ text ("No commits found for " ++ repo ++ ".") ] ]

            else
                List.map
                    (\c ->
                        let
                            ago =
                                if String.isEmpty c.date then
                                    ""

                                else
                                    relativeTime model.nowMs c.date
                        in
                        div [ class "term-commit-row" ]
                            ([ viewTermLink c.shortSha c.url "term-sha" False
                             , span [ class "term-commit-msg" ] [ text c.message ]
                             ]
                                ++ (if String.isEmpty ago then
                                        []

                                    else
                                        [ span [ class "term-commit-time" ] [ text ago ] ]
                                   )
                            )
                    )
                    commits

        OutGitLogError repo ->
            [ div [ class "term-line term-error" ] [ text ("git log: could not fetch commits for " ++ repo) ] ]

        OutGitLogUnsupported repo repoUrl ->
            [ div [ class "term-line term-muted" ]
                [ span [] [ text ("git log: live commit history is not available for " ++ repo ++ " \u{2014}") ]
                , viewTermLink "Open repo \u{2192}" repoUrl "term-link" False
                ]
            ]

        OutCompletions matches ->
            [ div [ class "term-line term-muted" ] [ text (String.join "  " matches) ] ]

        OutError errText ->
            [ div [ class "term-line term-error" ] [ text errText ] ]


viewProjectListRows : Model -> List (Html Msg)
viewProjectListRows model =
    let
        rows =
            List.map
                (\p ->
                    let
                        primaryUrl =
                            if String.isEmpty p.url then
                                p.repoUrl

                            else
                                p.url

                        topLangNodes =
                            case List.head p.languages of
                                Just topLang ->
                                    [ span [ class "lang-item" ]
                                        [ span [ class "lang-dot", style "background" topLang.color ] []
                                        , text topLang.name
                                        ]
                                    ]

                                Nothing ->
                                    []

                        commitNodes =
                            case p.commits of
                                Just c ->
                                    if c > 0 then
                                        [ span [ class "term-muted" ] [ text (String.fromInt c ++ " commits") ] ]

                                    else
                                        []

                                Nothing ->
                                    []

                        pushNodes =
                            case p.pushedAt of
                                Just iso ->
                                    let
                                        ago =
                                            relativeTime model.nowMs iso
                                    in
                                    if String.isEmpty ago then
                                        []

                                    else
                                        [ span [ class "term-muted" ] [ text ("pushed " ++ ago) ] ]

                                Nothing ->
                                    []

                        linkNodes =
                            if String.isEmpty p.url then
                                [ viewTermLink "Source" p.repoUrl "term-link" False ]

                            else
                                [ viewTermLink (p.cta ++ " \u{2197}") p.url "term-link" True
                                , viewTermLink "Source" p.repoUrl "term-link" False
                                ]
                    in
                    div [ class "term-ls-row" ]
                        [ div [ class "term-ls-main" ]
                            [ viewTermLink (p.slug ++ "/") primaryUrl "term-link term-strong" (not (String.isEmpty p.url))
                            , span [ class "term-muted" ] [ text p.title ]
                            ]
                        , div [ class "term-ls-meta" ]
                            (topLangNodes
                                ++ commitNodes
                                ++ pushNodes
                                ++ [ span [ class "term-ls-links" ] linkNodes ]
                            )
                        ]
                )
                model.projects

        footerRow =
            case model.totalRepos of
                Just total ->
                    if total > 0 && not (String.isEmpty model.config.site.allReposUrl) then
                        [ div [ class "term-line term-muted" ]
                            [ span [] [ text (String.fromInt (List.length model.projects) ++ " featured \u{00B7} " ++ String.fromInt total ++ " public repos \u{2014}") ]
                            , viewTermLink "Browse all \u{2192}" model.config.site.allReposUrl "term-link" False
                            ]
                        ]

                    else
                        []

                Nothing ->
                    []
    in
    rows ++ footerRow
