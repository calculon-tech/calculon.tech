module Terminal.Command exposing
    ( evalStartupOutput
    , executeCommand
    )

import Format
    exposing
        ( externalLinkInfo
        , openTargetHintList
        , openUsageText
        , parseShellArgs
        )
import Pinball
import Ports
    exposing
        ( sendBlurCmd
        , sendOpenUrlCmd
        , sendScrollBottomCmd
        , sendScrollTopCmd
        )
import Terminal.Boot exposing (finishBoot, scheduleBootTick)
import Terminal.Vfs exposing (cwdFullPath, resolvePath)
import Types
    exposing
        ( BootState(..)
        , Model
        , Msg
        , OutputBody(..)
        , ResolvedTarget(..)
        , hasEmail
        , initialBootDelayMs
        , maxHistory
        , maxInputLen
        , maxScrollback
        , modelEmail
        , normalizedStartupCommands
        )
import Url



-- COMMAND EXECUTION


appendScrollEntry : Maybe String -> OutputBody -> Model -> ( Model, Int )
appendScrollEntry maybeCmd body model =
    let
        entryId =
            model.nextEntryId

        entry =
            { id = entryId
            , promptDir = "~"
            , cmdText = maybeCmd
            , body = body
            }

        updatedList =
            model.scrollback ++ [ entry ]

        trimmedList =
            if List.length updatedList > maxScrollback then
                List.drop (List.length updatedList - maxScrollback) updatedList

            else
                updatedList
    in
    ( { model
        | scrollback = trimmedList
        , nextEntryId = entryId + 1
      }
    , entryId
    )


recordCommandHistory : String -> Model -> Model
recordCommandHistory trimmed model =
    let
        shouldAppend =
            case List.reverse model.history of
                [] ->
                    True

                last :: _ ->
                    last /= trimmed

        updatedHist =
            if shouldAppend then
                let
                    pushed =
                        model.history ++ [ trimmed ]
                in
                if List.length pushed > maxHistory then
                    List.drop (List.length pushed - maxHistory) pushed

                else
                    pushed

            else
                model.history
    in
    { model
        | history = updatedHist
        , histIdx = List.length updatedHist
        , draft = ""
        , tabCycle = Nothing
    }


resolveLsBody : Model -> List String -> OutputBody
resolveLsBody model args =
    let
        pathArgs =
            List.filter (\a -> not (String.startsWith "-" a)) args

        targetArg =
            List.head pathArgs |> Maybe.withDefault ""
    in
    if String.isEmpty targetArg then
        OutLsHome

    else
        case resolvePath model.config targetArg of
            TargetHome ->
                OutLsHome

            TargetAbout ->
                OutLsSingleFile "about.txt"

            TargetContact ->
                OutLsSingleFile "contact.txt"

            TargetNotFound raw ->
                OutError ("ls: cannot access '" ++ raw ++ "': No such file or directory")


resolveCatBody : Model -> String -> OutputBody
resolveCatBody model argStr =
    if String.isEmpty argStr then
        OutAsciiCat

    else
        case resolvePath model.config argStr of
            TargetAbout ->
                OutBio

            TargetContact ->
                OutContact False

            TargetHome ->
                OutError ("cat: " ++ argStr ++ ": Is a directory")

            TargetNotFound raw ->
                OutError ("cat: " ++ raw ++ ": No such file or directory. Try cat about.txt or cat contact.txt")


evalStartupOutput : Model -> String -> List String -> String -> OutputBody
evalStartupOutput model cmd args argStr =
    case cmd of
        "help" ->
            OutHelp

        "?" ->
            OutHelp

        "whoami" ->
            OutWhoami

        "pwd" ->
            OutPwd (cwdFullPath model.config.site)

        "mail" ->
            OutContact False

        "email" ->
            OutContact False

        "ls" ->
            resolveLsBody model args

        "cat" ->
            resolveCatBody model argStr

        "git" ->
            gitOutput args

        _ ->
            OutError ("command not found: " ++ cmd ++ " — try 'help'")


executeCommand : String -> Bool -> Model -> ( Model, Cmd Msg )
executeCommand rawInput recordHist model =
    let
        bounded =
            String.left maxInputLen rawInput

        trimmed =
            String.trim bounded
    in
    if String.isEmpty trimmed then
        ( model, Cmd.none )

    else
        let
            modelWithHist =
                if recordHist then
                    recordCommandHistory trimmed model

                else
                    { model | tabCycle = Nothing }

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
        in
        case cmd of
            "clear" ->
                let
                    settled =
                        finishBoot modelWithHist
                in
                ( { settled
                    | isCleared = True
                    , scrollback = []
                  }
                , sendScrollTopCmd
                )

            "reset" ->
                let
                    newRunId =
                        modelWithHist.bootRunId + 1

                    startupCmds =
                        normalizedStartupCommands modelWithHist.config
                in
                if modelWithHist.reducedMotion || List.isEmpty startupCmds then
                    ( { modelWithHist
                        | isCleared = False
                        , scrollback = []
                        , bootState = BootDone
                        , bootRunId = newRunId
                      }
                    , sendScrollTopCmd
                    )

                else
                    ( { modelWithHist
                        | isCleared = False
                        , scrollback = []
                        , isFocused = False
                        , bootState = BootTyping { runId = newRunId, cmdIndex = 0, charCount = 0 }
                        , bootRunId = newRunId
                      }
                    , Cmd.batch
                        [ sendScrollTopCmd
                        , scheduleBootTick newRunId initialBootDelayMs
                        ]
                    )

            "exit" ->
                ( modelWithHist
                , sendBlurCmd
                )

            "help" ->
                let
                    ( m2, _ ) =
                        appendScrollEntry (Just trimmed) OutHelp modelWithHist
                in
                ( m2, sendScrollBottomCmd )

            "?" ->
                let
                    ( m2, _ ) =
                        appendScrollEntry (Just trimmed) OutHelp modelWithHist
                in
                ( m2, sendScrollBottomCmd )

            "whoami" ->
                let
                    ( m2, _ ) =
                        appendScrollEntry (Just trimmed) OutWhoami modelWithHist
                in
                ( m2, sendScrollBottomCmd )

            "pinball" ->
                let
                    ( m2, _ ) =
                        appendScrollEntry (Just trimmed) OutPinball modelWithHist

                    ( nextPinball, pbCmd ) =
                        Pinball.startGame m2.pinball
                in
                ( { m2 | isFocused = False, pinball = nextPinball }
                , Cmd.batch
                    [ sendBlurCmd
                    , sendScrollBottomCmd
                    , Cmd.map Types.PinballMsg pbCmd
                    ]
                )

            "finger" ->
                let
                    ( m2, _ ) =
                        appendScrollEntry (Just trimmed) OutBio modelWithHist
                in
                ( m2, sendScrollBottomCmd )

            "whois" ->
                let
                    ( m2, _ ) =
                        appendScrollEntry (Just trimmed) OutBio modelWithHist
                in
                ( m2, sendScrollBottomCmd )

            "pwd" ->
                let
                    ( m2, _ ) =
                        appendScrollEntry (Just trimmed) (OutPwd (cwdFullPath modelWithHist.config.site)) modelWithHist
                in
                ( m2, sendScrollBottomCmd )

            "contact" ->
                let
                    ( m2, _ ) =
                        appendScrollEntry (Just trimmed) (OutContact False) modelWithHist
                in
                ( m2, sendScrollBottomCmd )

            "mail" ->
                executeMail "mail" trimmed modelWithHist

            "email" ->
                executeMail "email" trimmed modelWithHist

            "cd" ->
                executeCd trimmed argStr modelWithHist

            "ls" ->
                let
                    ( m2, _ ) =
                        appendScrollEntry (Just trimmed) (resolveLsBody modelWithHist args) modelWithHist
                in
                ( m2, sendScrollBottomCmd )

            "cat" ->
                let
                    ( m2, _ ) =
                        appendScrollEntry (Just trimmed) (resolveCatBody modelWithHist argStr) modelWithHist
                in
                ( m2, sendScrollBottomCmd )

            "open" ->
                executeOpen trimmed argStr modelWithHist

            "git" ->
                let
                    ( m2, _ ) =
                        appendScrollEntry (Just trimmed) (gitOutput args) modelWithHist
                in
                ( m2, sendScrollBottomCmd )

            _ ->
                let
                    ( m2, _ ) =
                        appendScrollEntry (Just trimmed) (OutError ("command not found: " ++ cmd ++ " — try 'help'")) modelWithHist
                in
                ( m2, sendScrollBottomCmd )


executeMail : String -> String -> Model -> ( Model, Cmd Msg )
executeMail cmdName trimmed model =
    if hasEmail model.config then
        let
            emailAddr =
                modelEmail model

            rawArgs =
                trimmed
                    |> String.dropLeft (String.length cmdName)
                    |> String.trim

            parsedArgs =
                parseShellArgs rawArgs
        in
        case parsedArgs of
            [] ->
                let
                    mailtoUrl =
                        "mailto:" ++ emailAddr

                    ( m2, _ ) =
                        appendScrollEntry (Just trimmed) (OutOpen "mail" mailtoUrl emailAddr) model
                in
                ( m2
                , Cmd.batch
                    [ sendOpenUrlCmd mailtoUrl
                    , sendScrollBottomCmd
                    ]
                )

            "-s" :: subjParts ->
                let
                    subject =
                        String.join " " subjParts
                            |> String.trim
                in
                if String.isEmpty subject then
                    let
                        ( m2, _ ) =
                            appendScrollEntry (Just trimmed) (OutError "usage: mail [-s subject]") model
                    in
                    ( m2, sendScrollBottomCmd )

                else
                    let
                        mailtoUrl =
                            "mailto:" ++ emailAddr ++ "?subject=" ++ Url.percentEncode subject

                        ( m2, _ ) =
                            appendScrollEntry (Just trimmed) (OutOpen "mail" mailtoUrl emailAddr) model
                    in
                    ( m2
                    , Cmd.batch
                        [ sendOpenUrlCmd mailtoUrl
                        , sendScrollBottomCmd
                        ]
                    )

            _ ->
                let
                    ( m2, _ ) =
                        appendScrollEntry (Just trimmed) (OutError "usage: mail [-s subject]") model
                in
                ( m2, sendScrollBottomCmd )

    else
        let
            ( m2, _ ) =
                appendScrollEntry (Just trimmed) (OutError "mail: no email address configured") model
        in
        ( m2, sendScrollBottomCmd )


executeCd : String -> String -> Model -> ( Model, Cmd Msg )
executeCd trimmed argStr model =
    let
        directoryError =
            let
                ( m2, _ ) =
                    appendScrollEntry (Just trimmed) (OutError ("cd: not a directory: " ++ argStr)) model
            in
            ( m2, sendScrollBottomCmd )
    in
    case resolvePath model.config argStr of
        TargetHome ->
            ( model, Cmd.none )

        TargetAbout ->
            directoryError

        TargetContact ->
            directoryError

        TargetNotFound raw ->
            let
                ( m2, _ ) =
                    appendScrollEntry (Just trimmed) (OutError ("cd: no such file or directory: " ++ raw)) model
            in
            ( m2, sendScrollBottomCmd )


executeOpen : String -> String -> Model -> ( Model, Cmd Msg )
executeOpen trimmed argStr model =
    if String.isEmpty argStr then
        let
            ( m2, _ ) =
                appendScrollEntry (Just trimmed) (OutError (openUsageText model.config)) model
        in
        ( m2, sendScrollBottomCmd )

    else
        let
            lowerKey =
                String.toLower argStr
        in
        if lowerKey == "email" || lowerKey == "mail" || lowerKey == "contact" || lowerKey == "contact.txt" then
            if hasEmail model.config then
                let
                    emailAddr =
                        modelEmail model

                    mailtoUrl =
                        "mailto:" ++ emailAddr

                    ( m2, _ ) =
                        appendScrollEntry (Just trimmed) (OutOpen "email" mailtoUrl emailAddr) model
                in
                ( m2
                , Cmd.batch
                    [ sendOpenUrlCmd mailtoUrl
                    , sendScrollBottomCmd
                    ]
                )

            else
                let
                    ( m2, _ ) =
                        appendScrollEntry (Just trimmed) (OutError "open: no email address configured") model
                in
                ( m2, sendScrollBottomCmd )

        else
            case externalLinkInfo model.config lowerKey of
                Just ext ->
                    let
                        ( m2, _ ) =
                            appendScrollEntry (Just trimmed) (OutOpen ext.label ext.url ext.url) model
                    in
                    ( m2
                    , Cmd.batch
                        [ sendOpenUrlCmd ext.url
                        , sendScrollBottomCmd
                        ]
                    )

                Nothing ->
                    case resolvePath model.config argStr of
                        TargetContact ->
                            if hasEmail model.config then
                                let
                                    emailAddr =
                                        modelEmail model

                                    mailtoUrl =
                                        "mailto:" ++ emailAddr

                                    ( m2, _ ) =
                                        appendScrollEntry (Just trimmed) (OutOpen "email" mailtoUrl emailAddr) model
                                in
                                ( m2
                                , Cmd.batch
                                    [ sendOpenUrlCmd mailtoUrl
                                    , sendScrollBottomCmd
                                    ]
                                )

                            else
                                let
                                    ( m2, _ ) =
                                        appendScrollEntry (Just trimmed) (OutError "open: no email address configured") model
                                in
                                ( m2, sendScrollBottomCmd )

                        _ ->
                            let
                                ( m2, _ ) =
                                    appendScrollEntry (Just trimmed) (OutError ("open: unknown target '" ++ argStr ++ "' — try " ++ openTargetHintList model.config)) model
                            in
                            ( m2, sendScrollBottomCmd )


gitOutput : List String -> OutputBody
gitOutput args =
    case args of
        [ "status" ] ->
            OutGitStatus

        _ ->
            OutGitHelp
