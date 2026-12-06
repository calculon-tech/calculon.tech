module Main exposing (main)

import Api exposing (fetchProjectCmds, fetchTotalRepos)
import Browser
import Dict
import Format exposing (normalizeLanguages, safeHref)
import Pinball
import Ports
    exposing
        ( sendBlurCmd
        , sendCopyCmd
        , sendFocusCmd
        , sendScrollBottomCmd
        , sendScrollTopCmd
        , shortcutPressed
        , typeChar
        )
import SiteConfig exposing (GitForge(..))
import Task
import Terminal.Boot exposing (advanceBoot, finishBoot, scheduleBootTick)
import Terminal.Command exposing (executeCommand)
import Terminal.Vfs exposing (handleTabComplete)
import Time
import Types
    exposing
        ( BootState(..)
        , Cwd(..)
        , Flags
        , Model
        , Msg(..)
        , OutputBody(..)
        , Project
        , ScrollEntry
        , initialBootDelayMs
        , maxInputLen
        , normalizedStartupCommands
        , projectFromConfig
        )
import View.Terminal exposing (viewViewport)


main : Program Flags Model Msg
main =
    Browser.document
        { init = init
        , update = update
        , subscriptions = subscriptions
        , view = view
        }



-- INITIALIZATION


init : Flags -> ( Model, Cmd Msg )
init flags =
    let
        cfg =
            SiteConfig.decodeConfig flags.siteOrigin flags.config

        cleanVisitorInfo =
            if String.isEmpty (String.trim flags.visitorInfo) then
                cfg.site.promptUser

            else
                String.trim flags.visitorInfo

        projs =
            List.map projectFromConfig cfg.projects

        startupCmds =
            normalizedStartupCommands cfg

        ( initialBootState, initialBootRunId, bootCmds ) =
            if flags.reducedMotion || flags.skipBoot || List.isEmpty startupCmds then
                ( BootDone, 0, [] )

            else
                ( BootTyping { runId = 1, cmdIndex = 0, charCount = 0 }
                , 1
                , [ scheduleBootTick 1 initialBootDelayMs ]
                )

        totalReposCmds =
            if not (String.isEmpty cfg.site.forgeApiBase) && not (String.isEmpty cfg.site.allReposUrl) then
                [ fetchTotalRepos cfg.site.forgeApiBase ]

            else
                []

        ( initialPinball, pinballInitCmd ) =
            Pinball.init flags.reducedMotion flags.siteOrigin flags.pinball
    in
    ( { config = cfg
      , reducedMotion = flags.reducedMotion
      , visitorInfo = cleanVisitorInfo
      , nowMs = 0
      , cwd = HomeDir
      , projects = projs
      , totalRepos = Nothing
      , input = ""
      , isFocused = False
      , isCleared = False
      , bootState = initialBootState
      , bootRunId = initialBootRunId
      , history = []
      , histIdx = 0
      , draft = ""
      , scrollback = []
      , nextEntryId = 1
      , tabCycle = Nothing
      , copiedKey = Nothing
      , pinball = initialPinball
      }
    , Cmd.batch
        (Task.perform Tick Time.now
            :: Cmd.map PinballMsg pinballInitCmd
            :: bootCmds
            ++ totalReposCmds
            ++ List.concatMap (fetchProjectCmds cfg.site.forgeApiBase) projs
        )
    )


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ shortcutPressed ShortcutReceived
        , typeChar TypeChar
        , Time.every 30000 Tick
        , Sub.map PinballMsg (Pinball.subscriptions model.pinball)
        ]



-- UPDATE


updateProject : String -> (Project -> Project) -> List Project -> List Project
updateProject slug fn projects =
    List.map
        (\p ->
            if p.slug == slug then
                fn p

            else
                p
        )
        projects


updateScrollEntry : Int -> (ScrollEntry -> ScrollEntry) -> List ScrollEntry -> List ScrollEntry
updateScrollEntry targetId fn entries =
    List.map
        (\e ->
            if e.id == targetId then
                fn e

            else
                e
        )
        entries


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        InputChanged raw ->
            ( { model
                | input = String.left maxInputLen raw
                , tabCycle = Nothing
              }
            , Cmd.none
            )

        InputFocused ->
            let
                settled =
                    finishBoot model
            in
            ( { settled | isFocused = True }, Cmd.none )

        InputBlurred ->
            ( { model | isFocused = False }, Cmd.none )

        PromptRowClicked ->
            let
                settled =
                    finishBoot model
            in
            ( { settled | isFocused = True }, sendFocusCmd False )

        FormSubmitted ->
            let
                val =
                    model.input
            in
            executeCommand val True { model | input = "", tabCycle = Nothing }

        KeyPressed key isCtrlL ->
            if isCtrlL then
                let
                    settled =
                        finishBoot model
                in
                ( { settled
                    | isCleared = True
                    , scrollback = []
                    , tabCycle = Nothing
                  }
                , sendScrollTopCmd
                )

            else if key == "Escape" then
                ( { model | isFocused = False, tabCycle = Nothing }, sendBlurCmd )

            else if key == "Tab" then
                handleTabComplete model

            else if key == "ArrowUp" then
                if List.isEmpty model.history then
                    ( model, Cmd.none )

                else
                    let
                        histLen =
                            List.length model.history

                        savedDraft =
                            if model.histIdx == histLen then
                                model.input

                            else
                                model.draft

                        newIdx =
                            max 0 (model.histIdx - 1)

                        histVal =
                            model.history
                                |> List.drop newIdx
                                |> List.head
                                |> Maybe.withDefault model.input
                    in
                    ( { model
                        | histIdx = newIdx
                        , draft = savedDraft
                        , input = histVal
                        , tabCycle = Nothing
                      }
                    , Cmd.none
                    )

            else if key == "ArrowDown" then
                if List.isEmpty model.history then
                    ( model, Cmd.none )

                else
                    let
                        histLen =
                            List.length model.history
                    in
                    if model.histIdx < histLen - 1 then
                        let
                            newIdx =
                                model.histIdx + 1

                            histVal =
                                model.history
                                    |> List.drop newIdx
                                    |> List.head
                                    |> Maybe.withDefault ""
                        in
                        ( { model
                            | histIdx = newIdx
                            , input = histVal
                            , tabCycle = Nothing
                          }
                        , Cmd.none
                        )

                    else
                        ( { model
                            | histIdx = histLen
                            , input = model.draft
                            , tabCycle = Nothing
                          }
                        , Cmd.none
                        )

            else
                ( model, Cmd.none )

        ShortcutReceived kind ->
            case kind of
                "focus" ->
                    let
                        settled =
                            finishBoot model
                    in
                    ( { settled | isFocused = True }, sendFocusCmd True )

                "clear" ->
                    let
                        settled =
                            finishBoot model
                    in
                    ( { settled
                        | isCleared = True
                        , scrollback = []
                        , tabCycle = Nothing
                      }
                    , sendScrollTopCmd
                    )

                _ ->
                    if String.startsWith "clearCopy:" kind then
                        let
                            k =
                                String.dropLeft 10 kind
                        in
                        if model.copiedKey == Just k then
                            ( { model | copiedKey = Nothing }, Cmd.none )

                        else
                            ( model, Cmd.none )

                    else
                        ( model, Cmd.none )

        TypeChar ch ->
            let
                settled =
                    finishBoot model
            in
            ( { settled
                | input = String.left maxInputLen (settled.input ++ ch)
                , isFocused = True
                , tabCycle = Nothing
              }
            , sendFocusCmd True
            )

        RunChipCommand cmd ->
            let
                settled =
                    finishBoot model

                ( m2, effectCmd ) =
                    executeCommand cmd True { settled | tabCycle = Nothing }
            in
            if m2.bootState == BootDone && not (Pinball.isActive m2.pinball) then
                ( m2
                , Cmd.batch
                    [ effectCmd
                    , sendFocusCmd False
                    ]
                )

            else
                ( m2, effectCmd )

        CopyClicked key textVal ->
            ( { model | copiedKey = Just key }
            , sendCopyCmd key textVal
            )

        ClearCopied key ->
            if model.copiedKey == Just key then
                ( { model | copiedKey = Nothing }, Cmd.none )

            else
                ( model, Cmd.none )

        BootTick runId ->
            advanceBoot runId model

        Tick posix ->
            ( { model | nowMs = Time.posixToMillis posix }, Cmd.none )

        PinballMsg pbMsg ->
            let
                ( nextPinball, pbCmd ) =
                    Pinball.update pbMsg model.pinball
            in
            ( { model | pinball = nextPinball }, Cmd.map PinballMsg pbCmd )

        GotRepoMeta slug (Ok meta) ->
            let
                updated =
                    updateProject slug
                        (\p ->
                            let
                                isSameOriginForgejo =
                                    case p.forge of
                                        Forgejo info ->
                                            info.isSameOrigin

                                        _ ->
                                            False

                                -- Keep same-origin Forgejo links relative so they stay in-tab.
                                newRepoUrl =
                                    if isSameOriginForgejo then
                                        p.repoUrl

                                    else if not (String.isEmpty meta.htmlUrl) then
                                        safeHref meta.htmlUrl p.repoUrl

                                    else
                                        p.repoUrl

                                newCloneUrl =
                                    if String.startsWith "http://" meta.cloneUrl || String.startsWith "https://" meta.cloneUrl then
                                        meta.cloneUrl

                                    else
                                        p.cloneUrl

                                newDescription =
                                    if not (String.isEmpty meta.description) then
                                        meta.description

                                    else
                                        p.description

                                newUrl =
                                    if String.isEmpty p.url && not (String.isEmpty meta.homepage) then
                                        safeHref meta.homepage ""

                                    else
                                        p.url

                                newCta =
                                    if not p.hasCustomCta && String.isEmpty p.url && not (String.isEmpty newUrl) then
                                        "Live"

                                    else
                                        p.cta

                                newPrimaryLang =
                                    if String.isEmpty meta.language then
                                        p.primaryLang

                                    else
                                        meta.language

                                newLangs =
                                    if List.isEmpty p.languages && not (String.isEmpty newPrimaryLang) then
                                        normalizeLanguages Dict.empty newPrimaryLang

                                    else
                                        p.languages

                                newPushedAt =
                                    case p.pushedAt of
                                        Just _ ->
                                            p.pushedAt

                                        Nothing ->
                                            if String.isEmpty meta.updatedAt then
                                                Nothing

                                            else
                                                Just meta.updatedAt
                            in
                            { p
                                | repoUrl = newRepoUrl
                                , cloneUrl = newCloneUrl
                                , description = newDescription
                                , url = newUrl
                                , cta = newCta
                                , primaryLang = newPrimaryLang
                                , languages = newLangs
                                , stars = meta.stars
                                , forks = meta.forks
                                , pushedAt = newPushedAt
                            }
                        )
                        model.projects
            in
            ( { model | projects = updated }, Cmd.none )

        GotRepoMeta _ (Err _) ->
            ( model, Cmd.none )

        GotRepoCommits slug (Ok payload) ->
            let
                updated =
                    updateProject slug
                        (\p ->
                            { p
                                | commits =
                                    case payload.count of
                                        Just c ->
                                            Just c

                                        Nothing ->
                                            p.commits
                                , pushedAt =
                                    case payload.latestDate of
                                        Just d ->
                                            Just d

                                        Nothing ->
                                            p.pushedAt
                            }
                        )
                        model.projects
            in
            ( { model | projects = updated }, Cmd.none )

        GotRepoCommits _ (Err _) ->
            ( model, Cmd.none )

        GotRepoLangs slug (Ok langDict) ->
            let
                updated =
                    updateProject slug
                        (\p ->
                            { p | languages = normalizeLanguages langDict p.primaryLang }
                        )
                        model.projects
            in
            ( { model | projects = updated }, Cmd.none )

        GotRepoLangs _ (Err _) ->
            ( model, Cmd.none )

        GotRepoTags slug (Ok maybeTags) ->
            let
                updated =
                    updateProject slug
                        (\p -> { p | tags = maybeTags })
                        model.projects
            in
            ( { model | projects = updated }, Cmd.none )

        GotRepoTags _ (Err _) ->
            ( model, Cmd.none )

        GotTotalRepos (Ok maybeTotal) ->
            ( { model | totalRepos = maybeTotal }, Cmd.none )

        GotTotalRepos (Err _) ->
            ( model, Cmd.none )

        GotGitLog entryId repo (Ok commits) ->
            let
                updatedScroll =
                    updateScrollEntry entryId
                        (\e -> { e | body = OutGitLogLoaded repo (List.take 3 commits) })
                        model.scrollback
            in
            ( { model | scrollback = updatedScroll }, sendScrollBottomCmd )

        GotGitLog entryId repo (Err _) ->
            let
                updatedScroll =
                    updateScrollEntry entryId
                        (\e -> { e | body = OutGitLogError repo })
                        model.scrollback
            in
            ( { model | scrollback = updatedScroll }, sendScrollBottomCmd )



-- VIEW


view : Model -> Browser.Document Msg
view model =
    { title = model.config.site.title
    , body = [ viewViewport model ]
    }
