module Main exposing (main)

import Api exposing (fetchTotalRepos)
import Browser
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
import SiteConfig
import Terminal.Boot exposing (advanceBoot, finishBoot, scheduleBootTick)
import Terminal.Command exposing (executeCommand)
import Terminal.Vfs exposing (handleTabComplete)
import Types
    exposing
        ( BootState(..)
        , Flags
        , Model
        , Msg(..)
        , OutputBody(..)
        , ScrollEntry
        , initialBootDelayMs
        , maxInputLen
        , normalizedStartupCommands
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
            SiteConfig.decodeConfig flags.config

        cleanVisitorInfo =
            if String.isEmpty (String.trim flags.visitorInfo) then
                cfg.site.promptUser

            else
                String.trim flags.visitorInfo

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
        (Cmd.map PinballMsg pinballInitCmd
            :: bootCmds
            ++ totalReposCmds
        )
    )


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ shortcutPressed ShortcutReceived
        , typeChar TypeChar
        , Sub.map PinballMsg (Pinball.subscriptions model.pinball)
        ]



-- UPDATE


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

        PinballMsg pbMsg ->
            let
                ( nextPinball, pbCmd ) =
                    Pinball.update pbMsg model.pinball
            in
            ( { model | pinball = nextPinball }, Cmd.map PinballMsg pbCmd )

        GotTotalRepos (Ok maybeTotal) ->
            ( { model | totalRepos = maybeTotal }, Cmd.none )

        GotTotalRepos (Err _) ->
            ( model, Cmd.none )



-- VIEW


view : Model -> Browser.Document Msg
view model =
    { title = model.config.site.title
    , body = [ viewViewport model ]
    }
