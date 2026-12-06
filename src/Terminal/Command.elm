module Terminal.Command exposing
    ( evalStartupOutput
    , executeCommand
    )

import Api exposing (fetchGitLogCmd)
import Format
    exposing
        ( externalLinkInfo
        , formatSlugList
        , openTargetHintList
        , openUsageText
        , parseShellArgs
        , projectSlugHints
        )
import Pinball
import Ports
    exposing
        ( sendBlurCmd
        , sendOpenUrlCmd
        , sendScrollBottomCmd
        , sendScrollTopCmd
        )
import SiteConfig exposing (SiteConfig)
import Terminal.Boot exposing (finishBoot, scheduleBootTick)
import Terminal.Vfs exposing (cwdFullPath, cwdPromptDir, findProjectByName, resolvePath)
import Types
    exposing
        ( BootState(..)
        , Cwd(..)
        , Model
        , Msg
        , OutputBody(..)
        , Project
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
            , promptDir = cwdPromptDir model.cwd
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


resolveLsBody : Cwd -> Model -> List String -> OutputBody
resolveLsBody cwd model args =
    let
        pathArgs =
            List.filter (\a -> not (String.startsWith "-" a)) args

        targetArg =
            List.head pathArgs |> Maybe.withDefault ""
    in
    if String.isEmpty targetArg then
        case cwd of
            HomeDir ->
                OutLsHome

            ProjectsDir ->
                OutLsProjects

            ProjectDir slug ->
                case findProjectByName model.projects slug of
                    Just proj ->
                        OutProjectDetail proj True

                    Nothing ->
                        OutLsProjects

    else
        case resolvePath model.config cwd model.projects targetArg of
            TargetHome ->
                OutLsHome

            TargetProjectsDir ->
                OutLsProjects

            TargetProject proj ->
                OutProjectDetail proj True

            TargetProjectReadme proj ->
                OutLsSingleFile ("projects/" ++ proj.slug ++ "/README.md")

            TargetAbout ->
                OutLsSingleFile "about.txt"

            TargetContact ->
                OutLsSingleFile "contact.txt"

            TargetNotFound raw ->
                OutError ("ls: cannot access '" ++ raw ++ "': No such file or directory")


resolveCatBody : Cwd -> Model -> String -> OutputBody
resolveCatBody cwd model argStr =
    if String.isEmpty argStr then
        OutAsciiCat

    else
        case resolvePath model.config cwd model.projects argStr of
            TargetAbout ->
                OutBio

            TargetContact ->
                OutContact False

            TargetProject proj ->
                OutProjectDetail proj True

            TargetProjectReadme proj ->
                OutProjectDetail proj True

            TargetHome ->
                OutError ("cat: " ++ argStr ++ ": Is a directory")

            TargetProjectsDir ->
                OutError ("cat: " ++ argStr ++ ": Is a directory \u{2014} try 'ls projects'")

            TargetNotFound raw ->
                let
                    ( _, secondSlug, _ ) =
                        projectSlugHints model.projects

                    projTip =
                        if List.isEmpty model.projects then
                            "cat about.txt or cat contact.txt"

                        else
                            "cat " ++ secondSlug ++ ", cat about.txt, or cat contact.txt"
                in
                OutError ("cat: " ++ raw ++ ": No such file or directory \u{2014} try: " ++ projTip)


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
            OutPwd (cwdFullPath model.config.site HomeDir)

        "mail" ->
            OutContact False

        "email" ->
            OutContact False

        "ls" ->
            resolveLsBody HomeDir model args

        "cat" ->
            resolveCatBody HomeDir model argStr

        "git" ->
            case args of
                [] ->
                    OutGitHelp

                subRaw :: rest ->
                    case String.toLower subRaw of
                        "status" ->
                            OutGitStatus

                        "clone" ->
                            case resolveGitProject model.config HomeDir model.projects (String.join " " rest) of
                                Just proj ->
                                    OutGitClone proj

                                Nothing ->
                                    OutGitHelp

                        _ ->
                            OutGitHelp

        _ ->
            OutError ("command not found: " ++ cmd ++ " \u{2014} try 'help'")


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
                        , cwd = HomeDir
                        , scrollback = []
                        , bootState = BootDone
                        , bootRunId = newRunId
                      }
                    , sendScrollTopCmd
                    )

                else
                    ( { modelWithHist
                        | isCleared = False
                        , cwd = HomeDir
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
                        appendScrollEntry (Just trimmed) (OutPwd (cwdFullPath modelWithHist.config.site modelWithHist.cwd)) modelWithHist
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
                        appendScrollEntry (Just trimmed) (resolveLsBody modelWithHist.cwd modelWithHist args) modelWithHist
                in
                ( m2, sendScrollBottomCmd )

            "projects" ->
                let
                    ( m2, _ ) =
                        appendScrollEntry (Just trimmed) OutLsProjects modelWithHist
                in
                ( m2, sendScrollBottomCmd )

            "cat" ->
                let
                    ( m2, _ ) =
                        appendScrollEntry (Just trimmed) (resolveCatBody modelWithHist.cwd modelWithHist argStr) modelWithHist
                in
                ( m2, sendScrollBottomCmd )

            "open" ->
                executeOpen trimmed argStr modelWithHist

            "git" ->
                executeGit trimmed args modelWithHist

            _ ->
                let
                    ( m2, _ ) =
                        appendScrollEntry (Just trimmed) (OutError ("command not found: " ++ cmd ++ " \u{2014} try 'help'")) modelWithHist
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
    if String.isEmpty argStr || argStr == "~" || argStr == "~/" then
        ( { model | cwd = HomeDir }, Cmd.none )

    else
        case resolvePath model.config model.cwd model.projects argStr of
            TargetHome ->
                ( { model | cwd = HomeDir }, Cmd.none )

            TargetProjectsDir ->
                ( { model | cwd = ProjectsDir }, Cmd.none )

            TargetProject proj ->
                ( { model | cwd = ProjectDir proj.slug }, Cmd.none )

            TargetProjectReadme _ ->
                let
                    ( m2, _ ) =
                        appendScrollEntry (Just trimmed) (OutError ("cd: not a directory: " ++ argStr)) model
                in
                ( m2, sendScrollBottomCmd )

            TargetAbout ->
                let
                    ( m2, _ ) =
                        appendScrollEntry (Just trimmed) (OutError ("cd: not a directory: " ++ argStr)) model
                in
                ( m2, sendScrollBottomCmd )

            TargetContact ->
                let
                    ( m2, _ ) =
                        appendScrollEntry (Just trimmed) (OutError ("cd: not a directory: " ++ argStr)) model
                in
                ( m2, sendScrollBottomCmd )

            TargetNotFound raw ->
                let
                    ( m2, _ ) =
                        appendScrollEntry (Just trimmed) (OutError ("cd: no such file or directory: " ++ raw)) model
                in
                ( m2, sendScrollBottomCmd )


executeOpen : String -> String -> Model -> ( Model, Cmd Msg )
executeOpen trimmed argStr model =
    if String.isEmpty argStr then
        case model.cwd of
            ProjectDir slug ->
                case findProjectByName model.projects slug of
                    Just proj ->
                        let
                            dest =
                                if String.isEmpty proj.url then
                                    proj.repoUrl

                                else
                                    proj.url

                            ( m2, _ ) =
                                appendScrollEntry (Just trimmed) (OutOpen proj.title dest dest) model
                        in
                        ( m2
                        , Cmd.batch
                            [ sendOpenUrlCmd dest
                            , sendScrollBottomCmd
                            ]
                        )

                    Nothing ->
                        let
                            ( m2, _ ) =
                                appendScrollEntry (Just trimmed) (OutError (openUsageText model.config)) model
                        in
                        ( m2, sendScrollBottomCmd )

            _ ->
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
                    case resolvePath model.config model.cwd model.projects argStr of
                        TargetProject proj ->
                            let
                                dest =
                                    if String.isEmpty proj.url then
                                        proj.repoUrl

                                    else
                                        proj.url

                                ( m2, _ ) =
                                    appendScrollEntry (Just trimmed) (OutOpen proj.title dest dest) model
                            in
                            ( m2
                            , Cmd.batch
                                [ sendOpenUrlCmd dest
                                , sendScrollBottomCmd
                                ]
                            )

                        TargetProjectReadme proj ->
                            let
                                ( m2, _ ) =
                                    appendScrollEntry (Just trimmed) (OutOpen proj.title proj.repoUrl proj.repoUrl) model
                            in
                            ( m2
                            , Cmd.batch
                                [ sendOpenUrlCmd proj.repoUrl
                                , sendScrollBottomCmd
                                ]
                            )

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
                                    appendScrollEntry (Just trimmed) (OutError ("open: unknown target '" ++ argStr ++ "' \u{2014} try " ++ openTargetHintList model.config)) model
                            in
                            ( m2, sendScrollBottomCmd )


resolveGitProject : SiteConfig -> Cwd -> List Project -> String -> Maybe Project
resolveGitProject cfg cwd projects targetArg =
    if String.isEmpty (String.trim targetArg) then
        case cwd of
            ProjectDir slug ->
                findProjectByName projects slug

            _ ->
                Nothing

    else
        case resolvePath cfg cwd projects targetArg of
            TargetProject p ->
                Just p

            TargetProjectReadme p ->
                Just p

            _ ->
                Nothing


executeGit : String -> List String -> Model -> ( Model, Cmd Msg )
executeGit trimmed args model =
    let
        ( firstSlug, secondSlug, lastSlug ) =
            projectSlugHints model.projects
    in
    case args of
        [] ->
            let
                ( m2, _ ) =
                    appendScrollEntry (Just trimmed) OutGitHelp model
            in
            ( m2, sendScrollBottomCmd )

        subRaw :: rest ->
            let
                sub =
                    String.toLower subRaw

                targetArg =
                    String.join " " rest
            in
            if sub == "status" then
                let
                    ( m2, _ ) =
                        appendScrollEntry (Just trimmed) OutGitStatus model
                in
                ( m2, sendScrollBottomCmd )

            else if sub == "log" then
                case resolveGitProject model.config model.cwd model.projects targetArg of
                    Just proj ->
                        let
                            ( m2, entryId ) =
                                appendScrollEntry (Just trimmed) (OutGitLogLoading proj.repo) model
                        in
                        case fetchGitLogCmd model.config.site.forgeApiBase entryId proj of
                            Just logCmd ->
                                ( m2
                                , Cmd.batch
                                    [ logCmd
                                    , sendScrollBottomCmd
                                    ]
                                )

                            Nothing ->
                                let
                                    ( m3, _ ) =
                                        appendScrollEntry (Just trimmed) (OutGitLogUnsupported proj.repo proj.repoUrl) model
                                in
                                ( m3, sendScrollBottomCmd )

                    Nothing ->
                        if String.isEmpty (String.trim targetArg) then
                            let
                                ( m2, _ ) =
                                    appendScrollEntry (Just trimmed) (OutError ("usage: git log <project> (e.g. git log " ++ firstSlug ++ ")")) model
                            in
                            ( m2, sendScrollBottomCmd )

                        else
                            let
                                ( m2, _ ) =
                                    appendScrollEntry (Just trimmed) (OutError ("git log: unknown project '" ++ targetArg ++ "' \u{2014} try " ++ formatSlugList model.projects)) model
                            in
                            ( m2, sendScrollBottomCmd )

            else if sub == "clone" then
                case resolveGitProject model.config model.cwd model.projects targetArg of
                    Just proj ->
                        let
                            ( m2, _ ) =
                                appendScrollEntry (Just trimmed) (OutGitClone proj) model
                        in
                        ( m2, sendScrollBottomCmd )

                    Nothing ->
                        if String.isEmpty (String.trim targetArg) then
                            let
                                ( m2, _ ) =
                                    appendScrollEntry (Just trimmed) (OutError ("usage: git clone <project> (e.g. git clone " ++ secondSlug ++ ")")) model
                            in
                            ( m2, sendScrollBottomCmd )

                        else
                            let
                                ( m2, _ ) =
                                    appendScrollEntry (Just trimmed) (OutError ("git clone: unknown project '" ++ targetArg ++ "' \u{2014} try " ++ formatSlugList model.projects)) model
                            in
                            ( m2, sendScrollBottomCmd )

            else if sub == "open" || sub == "repo" then
                case resolveGitProject model.config model.cwd model.projects targetArg of
                    Just proj ->
                        let
                            ( m2, _ ) =
                                appendScrollEntry (Just trimmed) (OutOpen proj.repo proj.repoUrl proj.repo) model
                        in
                        ( m2
                        , Cmd.batch
                            [ sendOpenUrlCmd proj.repoUrl
                            , sendScrollBottomCmd
                            ]
                        )

                    Nothing ->
                        if String.isEmpty (String.trim targetArg) then
                            let
                                ( m2, _ ) =
                                    appendScrollEntry (Just trimmed) (OutError ("usage: git " ++ sub ++ " <project> (e.g. git " ++ sub ++ " " ++ lastSlug ++ ")")) model
                            in
                            ( m2, sendScrollBottomCmd )

                        else
                            let
                                ( m2, _ ) =
                                    appendScrollEntry (Just trimmed) (OutError ("git: unknown command or project '" ++ String.join " " args ++ "' \u{2014} try 'git' for usage")) model
                            in
                            ( m2, sendScrollBottomCmd )

            else
                case resolveGitProject model.config model.cwd model.projects (String.join " " args) of
                    Just proj ->
                        let
                            ( m2, _ ) =
                                appendScrollEntry (Just trimmed) (OutOpen proj.repo proj.repoUrl proj.repo) model
                        in
                        ( m2
                        , Cmd.batch
                            [ sendOpenUrlCmd proj.repoUrl
                            , sendScrollBottomCmd
                            ]
                        )

                    Nothing ->
                        let
                            ( m2, _ ) =
                                appendScrollEntry (Just trimmed) (OutError ("git: unknown command or project '" ++ String.join " " args ++ "' \u{2014} try 'git' for usage")) model
                        in
                        ( m2, sendScrollBottomCmd )
