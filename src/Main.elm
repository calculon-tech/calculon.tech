port module Main exposing (main)

import Browser
import Dict exposing (Dict)
import Html exposing (Attribute, Html, a, article, button, code, div, footer, form, h1, h2, header, input, label, main_, nav, node, p, pre, section, span, strong, text)
import Html.Attributes as Attr exposing (attribute, autocomplete, class, href, id, maxlength, name, placeholder, rel, spellcheck, style, target, title, type_, value)
import Html.Events exposing (onBlur, onClick, onFocus, onInput, onSubmit, preventDefaultOn)
import Http
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Process
import SiteConfig
    exposing
        ( AvatarConfig(..)
        , ContactLink
        , GitForge(..)
        , GitProjectConfig
        , SiteConfig
        , SiteMeta
        )
import Svg exposing (line, path, polyline, rect, svg)
import Svg.Attributes as SA
import Task
import Time
import Url


port sendIntent : Encode.Value -> Cmd msg


port shortcutPressed : (String -> msg) -> Sub msg


port typeChar : (String -> msg) -> Sub msg


main : Program Flags Model Msg
main =
    Browser.document
        { init = init
        , update = update
        , subscriptions = subscriptions
        , view = view
        }



-- CONSTANTS


maxInputLen : Int
maxInputLen =
    500


maxHistory : Int
maxHistory =
    50


maxScrollback : Int
maxScrollback =
    40


initialBootDelayMs : Float
initialBootDelayMs =
    180


charDelayMs : Float
charDelayMs =
    42


enterPauseMs : Float
enterPauseMs =
    180


nextCmdPauseMs : Float
nextCmdPauseMs =
    320


allCommands : List String
allCommands =
    [ "cat"
    , "cd"
    , "clear"
    , "contact"
    , "email"
    , "exit"
    , "finger"
    , "git"
    , "help"
    , "ls"
    , "mail"
    , "open"
    , "pinball"
    , "pwd"
    , "reset"
    , "whoami"
    , "whois"
    ]



-- TYPES


type alias Flags =
    { config : Decode.Value
    , siteOrigin : String
    , reducedMotion : Bool
    , skipBoot : Bool
    , visitorInfo : String
    }


type Cwd
    = HomeDir
    | ProjectsDir
    | ProjectDir String


type alias LangStat =
    { name : String
    , bytes : Int
    , pct : Int
    , color : String
    }


type alias Project =
    { forge : GitForge
    , repo : String
    , slug : String
    , title : String
    , url : String
    , cta : String
    , hasCustomCta : Bool
    , repoUrl : String
    , cloneUrl : String
    , description : String
    , readmeSummary : String
    , languages : List LangStat
    , primaryLang : String
    , commits : Maybe Int
    , tags : Maybe Int
    , stars : Int
    , forks : Int
    , pushedAt : Maybe String
    }


type alias CommitInfo =
    { sha : String
    , shortSha : String
    , message : String
    , date : String
    , url : String
    }


type ResolvedTarget
    = TargetHome
    | TargetProjectsDir
    | TargetProject Project
    | TargetProjectReadme Project
    | TargetAbout
    | TargetContact
    | TargetNotFound String


type OutputBody
    = OutHelp
    | OutBio
    | OutWhoami
    | OutPinball
    | OutPwd String
    | OutContact Bool
    | OutLsHome
    | OutLsProjects
    | OutLsSingleFile String
    | OutProjectDetail Project Bool
    | OutAsciiCat
    | OutOpen String String String
    | OutGitHelp
    | OutGitStatus
    | OutGitClone Project
    | OutGitLogLoading String
    | OutGitLogLoaded String (List CommitInfo)
    | OutGitLogError String
    | OutGitLogUnsupported String String
    | OutCompletions (List String)
    | OutError String


type alias ScrollEntry =
    { id : Int
    , promptDir : String
    , cmdText : Maybe String
    , body : OutputBody
    }


type alias TabCycle =
    { baseInput : String
    , matches : List String
    , index : Int
    }


type BootState
    = BootDone
    | BootTyping { runId : Int, cmdIndex : Int, charCount : Int }
    | BootPauseBeforePrint { runId : Int, cmdIndex : Int }
    | BootPauseBeforeNext { runId : Int, completedCount : Int }


type alias Model =
    { config : SiteConfig
    , reducedMotion : Bool
    , visitorInfo : String
    , nowMs : Int
    , cwd : Cwd
    , projects : List Project
    , totalRepos : Maybe Int
    , input : String
    , isFocused : Bool
    , isCleared : Bool
    , bootState : BootState
    , bootRunId : Int
    , history : List String
    , histIdx : Int
    , draft : String
    , scrollback : List ScrollEntry
    , nextEntryId : Int
    , tabCycle : Maybe TabCycle
    , copiedKey : Maybe String
    }


type Msg
    = InputChanged String
    | InputFocused
    | InputBlurred
    | PromptRowClicked
    | FormSubmitted
    | KeyPressed String Bool
    | ShortcutReceived String
    | TypeChar String
    | RunChipCommand String
    | CopyClicked String String
    | ClearCopied String
    | BootTick Int
    | Tick Time.Posix
    | GotRepoMeta String (Result Http.Error RepoMetaPayload)
    | GotRepoCommits String (Result Http.Error CommitCountPayload)
    | GotRepoLangs String (Result Http.Error (Dict String Int))
    | GotRepoTags String (Result Http.Error (Maybe Int))
    | GotTotalRepos (Result Http.Error (Maybe Int))
    | GotGitLog Int String (Result Http.Error (List CommitInfo))



-- INITIALIZATION


projectFromConfig : GitProjectConfig -> Project
projectFromConfig cfg =
    { forge = cfg.forge
    , repo = cfg.repo
    , slug = cfg.slug
    , title = cfg.title
    , url = cfg.url
    , cta = cfg.cta
    , hasCustomCta = cfg.hasCustomCta
    , repoUrl = cfg.repoUrl
    , cloneUrl = cfg.cloneUrl
    , description = cfg.description
    , readmeSummary = cfg.readmeSummary
    , languages = []
    , primaryLang = cfg.primaryLang
    , commits = Nothing
    , tags = Nothing
    , stars = 0
    , forks = 0
    , pushedAt = Nothing
    }


hasEmail : SiteConfig -> Bool
hasEmail cfg =
    not (String.isEmpty cfg.contact.emailUser)
        && not (String.isEmpty cfg.contact.emailDomain)


modelEmail : Model -> String
modelEmail model =
    if hasEmail model.config then
        model.config.contact.emailUser ++ "@" ++ model.config.contact.emailDomain

    else
        ""


normalizedStartupCommands : SiteConfig -> List String
normalizedStartupCommands cfg =
    cfg.startupCommands
        |> List.map String.trim
        |> List.filter (not << String.isEmpty)


scheduleBootTick : Int -> Float -> Cmd Msg
scheduleBootTick runId delayMs =
    Process.sleep delayMs
        |> Task.perform (\_ -> BootTick runId)


-- Incrementing bootRunId invalidates in-flight sleep timers from an interrupted run.
finishBoot : Model -> Model
finishBoot model =
    case model.bootState of
        BootDone ->
            model

        _ ->
            { model
                | bootState = BootDone
                , bootRunId = model.bootRunId + 1
            }


advanceBoot : Int -> Model -> ( Model, Cmd Msg )
advanceBoot runId model =
    if runId /= model.bootRunId then
        ( model, Cmd.none )

    else
        let
            commands =
                normalizedStartupCommands model.config
        in
        case model.bootState of
            BootDone ->
                ( model, Cmd.none )

            BootTyping state ->
                if state.runId /= runId then
                    ( model, Cmd.none )

                else
                    case commands |> List.drop state.cmdIndex |> List.head of
                        Nothing ->
                            ( { model | bootState = BootDone }, Cmd.none )

                        Just cmd ->
                            let
                                nextCount =
                                    state.charCount + 1
                            in
                            if nextCount < String.length cmd then
                                ( { model
                                    | bootState =
                                        BootTyping
                                            { runId = runId
                                            , cmdIndex = state.cmdIndex
                                            , charCount = nextCount
                                            }
                                  }
                                , scheduleBootTick runId charDelayMs
                                )

                            else
                                ( { model
                                    | bootState =
                                        BootPauseBeforePrint
                                            { runId = runId
                                            , cmdIndex = state.cmdIndex
                                            }
                                  }
                                , scheduleBootTick runId enterPauseMs
                                )

            BootPauseBeforePrint state ->
                if state.runId /= runId then
                    ( model, Cmd.none )

                else
                    ( { model
                        | bootState =
                            BootPauseBeforeNext
                                { runId = runId
                                , completedCount = state.cmdIndex + 1
                                }
                      }
                    , scheduleBootTick runId nextCmdPauseMs
                    )

            BootPauseBeforeNext state ->
                if state.runId /= runId then
                    ( model, Cmd.none )

                else if state.completedCount >= List.length commands then
                    ( { model | bootState = BootDone }, Cmd.none )

                else
                    ( { model
                        | bootState =
                            BootTyping
                                { runId = runId
                                , cmdIndex = state.completedCount
                                , charCount = 0
                                }
                      }
                    , scheduleBootTick runId charDelayMs
                    )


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
      }
    , Cmd.batch
        (Task.perform Tick Time.now
            :: bootCmds
            ++ totalReposCmds
            ++ List.concatMap (fetchProjectCmds cfg.site.forgeApiBase) projs
        )
    )


subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.batch
        [ shortcutPressed ShortcutReceived
        , typeChar TypeChar
        , Time.every 30000 Tick
        ]



-- HTTP & API HYDRATION


type alias RepoMetaPayload =
    { description : String
    , htmlUrl : String
    , cloneUrl : String
    , language : String
    , stars : Int
    , forks : Int
    , updatedAt : String
    , homepage : String
    }


type alias CommitCountPayload =
    { count : Maybe Int
    , latestDate : Maybe String
    }


forgejoRepoApiBase : String -> { origin : String, owner : String, repo : String, isSameOrigin : Bool } -> Maybe String
forgejoRepoApiBase forgeApiBase info =
    if info.isSameOrigin then
        if String.isEmpty forgeApiBase then
            Nothing

        else
            Just (forgeApiBase ++ "/repos/" ++ info.owner ++ "/" ++ info.repo)

    else
        Just (info.origin ++ "/api/v1/repos/" ++ info.owner ++ "/" ++ info.repo)


fetchProjectCmds : String -> Project -> List (Cmd Msg)
fetchProjectCmds forgeApiBase proj =
    case proj.forge of
        Forgejo info ->
            case forgejoRepoApiBase forgeApiBase info of
                Nothing ->
                    []

                Just base ->
                    [ Http.get
                        { url = base
                        , expect = Http.expectJson (GotRepoMeta proj.slug) decodeForgejoRepoMeta
                        }
                    , Http.get
                        { url = base ++ "/commits?limit=1&stat=false&verification=false&files=false"
                        , expect = expectJsonWithCount (GotRepoCommits proj.slug) decodeLatestCommitDate
                        }
                    , Http.get
                        { url = base ++ "/languages"
                        , expect = Http.expectJson (GotRepoLangs proj.slug) (Decode.dict Decode.int)
                        }
                    , Http.get
                        { url = base ++ "/tags?limit=1"
                        , expect = expectCountHeader (GotRepoTags proj.slug)
                        }
                    ]

        GitHub info ->
            let
                base =
                    "https://api.github.com/repos/" ++ info.owner ++ "/" ++ info.repo
            in
            [ Http.get
                { url = base
                , expect = Http.expectJson (GotRepoMeta proj.slug) decodeGitHubRepoMeta
                }
            , Http.get
                { url = base ++ "/commits?per_page=1"
                , expect = expectGitHubCommitCount (GotRepoCommits proj.slug)
                }
            , Http.get
                { url = base ++ "/languages"
                , expect = Http.expectJson (GotRepoLangs proj.slug) (Decode.dict Decode.int)
                }
            ]

        GenericGit _ ->
            []


fetchTotalRepos : String -> Cmd Msg
fetchTotalRepos apiBase =
    Http.get
        { url = apiBase ++ "/repos/search?limit=1"
        , expect = expectCountHeader GotTotalRepos
        }


fetchGitLogCmd : String -> Int -> Project -> Maybe (Cmd Msg)
fetchGitLogCmd forgeApiBase entryId proj =
    case proj.forge of
        Forgejo info ->
            forgejoRepoApiBase forgeApiBase info
                |> Maybe.map
                    (\base ->
                        Http.get
                            { url = base ++ "/commits?limit=3&stat=false&verification=false&files=false"
                            , expect = Http.expectJson (GotGitLog entryId proj.repo) (Decode.list (decodeCommitInfo proj.repoUrl))
                            }
                    )

        GitHub info ->
            Just
                (Http.get
                    { url = "https://api.github.com/repos/" ++ info.owner ++ "/" ++ info.repo ++ "/commits?per_page=3"
                    , expect = Http.expectJson (GotGitLog entryId proj.repo) (Decode.list (decodeCommitInfo proj.repoUrl))
                    }
                )

        GenericGit _ ->
            Nothing


expectCountHeader : (Result Http.Error (Maybe Int) -> msg) -> Http.Expect msg
expectCountHeader toMsg =
    Http.expectStringResponse toMsg
        (\response ->
            case response of
                Http.BadUrl_ url ->
                    Err (Http.BadUrl url)

                Http.Timeout_ ->
                    Err Http.Timeout

                Http.NetworkError_ ->
                    Err Http.NetworkError

                Http.BadStatus_ meta _ ->
                    Err (Http.BadStatus meta.statusCode)

                Http.GoodStatus_ meta _ ->
                    Ok (parseTotalCount meta.headers)
        )


expectJsonWithCount : (Result Http.Error CommitCountPayload -> msg) -> Decoder (Maybe String) -> Http.Expect msg
expectJsonWithCount toMsg dateDecoder =
    Http.expectStringResponse toMsg
        (\response ->
            case response of
                Http.BadUrl_ url ->
                    Err (Http.BadUrl url)

                Http.Timeout_ ->
                    Err Http.Timeout

                Http.NetworkError_ ->
                    Err Http.NetworkError

                Http.BadStatus_ meta _ ->
                    Err (Http.BadStatus meta.statusCode)

                Http.GoodStatus_ meta body ->
                    let
                        count =
                            parseTotalCount meta.headers

                        latestDate =
                            Decode.decodeString dateDecoder body
                                |> Result.withDefault Nothing
                    in
                    Ok { count = count, latestDate = latestDate }
        )


expectGitHubCommitCount : (Result Http.Error CommitCountPayload -> msg) -> Http.Expect msg
expectGitHubCommitCount toMsg =
    Http.expectStringResponse toMsg
        (\response ->
            case response of
                Http.BadUrl_ url ->
                    Err (Http.BadUrl url)

                Http.Timeout_ ->
                    Err Http.Timeout

                Http.NetworkError_ ->
                    Err Http.NetworkError

                Http.BadStatus_ meta _ ->
                    Err (Http.BadStatus meta.statusCode)

                Http.GoodStatus_ meta body ->
                    let
                        dates =
                            Decode.decodeString decodeCommitDates body
                                |> Result.withDefault []

                        latestDate =
                            List.head dates |> Maybe.andThen identity

                        count =
                            case parseGitHubLastPage meta.headers of
                                Just total ->
                                    Just total

                                Nothing ->
                                    if List.isEmpty dates then
                                        Nothing

                                    else
                                        Just (List.length dates)
                    in
                    Ok { count = count, latestDate = latestDate }
        )


parseTotalCount : Dict String String -> Maybe Int
parseTotalCount headers =
    headers
        |> Dict.foldl
            (\k v acc ->
                if String.toLower k == "x-total-count" then
                    String.toInt v

                else
                    acc
            )
            Nothing


parseGitHubLastPage : Dict String String -> Maybe Int
parseGitHubLastPage headers =
    headers
        |> Dict.foldl
            (\k v acc ->
                if String.toLower k == "link" then
                    extractLastPageFromLink v

                else
                    acc
            )
            Nothing


extractLastPageFromLink : String -> Maybe Int
extractLastPageFromLink linkHeader =
    let
        isLastSegment seg =
            let
                lower =
                    String.toLower seg
            in
            String.contains "rel=\"last\"" lower
                || String.contains "rel='last'" lower
                || String.contains "rel=last" lower

        extractUrl seg =
            case String.split "<" seg of
                _ :: afterOpen :: _ ->
                    afterOpen
                        |> String.split ">"
                        |> List.head

                _ ->
                    Nothing

        extractPageParam url =
            case String.split "?" url of
                _ :: query :: _ ->
                    query
                        |> String.split "&"
                        |> List.filter (String.startsWith "page=")
                        |> List.head
                        |> Maybe.map (String.dropLeft 5)
                        |> Maybe.andThen String.toInt

                _ ->
                    Nothing
    in
    linkHeader
        |> String.split ","
        |> List.filter isLastSegment
        |> List.head
        |> Maybe.andThen extractUrl
        |> Maybe.andThen extractPageParam


decodeForgejoRepoMeta : Decoder RepoMetaPayload
decodeForgejoRepoMeta =
    Decode.map8 RepoMetaPayload
        (Decode.oneOf [ Decode.field "description" Decode.string, Decode.succeed "" ])
        (Decode.oneOf [ Decode.field "html_url" Decode.string, Decode.succeed "" ])
        (Decode.oneOf [ Decode.field "clone_url" Decode.string, Decode.succeed "" ])
        (Decode.oneOf [ Decode.field "language" Decode.string, Decode.succeed "" ])
        (Decode.oneOf [ Decode.field "stars_count" Decode.int, Decode.succeed 0 ])
        (Decode.oneOf [ Decode.field "forks_count" Decode.int, Decode.succeed 0 ])
        (Decode.oneOf [ Decode.field "updated_at" Decode.string, Decode.succeed "" ])
        (Decode.oneOf [ Decode.field "website" Decode.string, Decode.succeed "" ])


decodeGitHubRepoMeta : Decoder RepoMetaPayload
decodeGitHubRepoMeta =
    Decode.map8 RepoMetaPayload
        (Decode.oneOf [ Decode.field "description" Decode.string, Decode.succeed "" ])
        (Decode.oneOf [ Decode.field "html_url" Decode.string, Decode.succeed "" ])
        (Decode.oneOf [ Decode.field "clone_url" Decode.string, Decode.succeed "" ])
        (Decode.oneOf [ Decode.field "language" Decode.string, Decode.succeed "" ])
        (Decode.oneOf [ Decode.field "stargazers_count" Decode.int, Decode.succeed 0 ])
        (Decode.oneOf [ Decode.field "forks_count" Decode.int, Decode.succeed 0 ])
        (Decode.oneOf
            [ Decode.field "pushed_at" Decode.string
            , Decode.field "updated_at" Decode.string
            , Decode.succeed ""
            ]
        )
        (Decode.oneOf [ Decode.field "homepage" Decode.string, Decode.succeed "" ])


decodeCommitDates : Decoder (List (Maybe String))
decodeCommitDates =
    Decode.list
        (Decode.oneOf
            [ Decode.at [ "commit", "committer", "date" ] Decode.string |> Decode.map Just
            , Decode.field "created" Decode.string |> Decode.map Just
            , Decode.succeed Nothing
            ]
        )


decodeLatestCommitDate : Decoder (Maybe String)
decodeLatestCommitDate =
    decodeCommitDates
        |> Decode.map (List.head >> Maybe.andThen identity)


decodeCommitInfo : String -> Decoder CommitInfo
decodeCommitInfo repoUrl =
    Decode.map4
        (\sha msg date htmlUrl ->
            let
                shortSha =
                    if String.isEmpty sha then
                        "-------"

                    else
                        String.left 7 sha

                firstLine =
                    msg
                        |> String.lines
                        |> List.head
                        |> Maybe.withDefault "(no message)"

                safeUrl =
                    if not (String.isEmpty htmlUrl) then
                        safeHref htmlUrl repoUrl

                    else if not (String.isEmpty sha) then
                        repoUrl ++ "/commit/" ++ sha

                    else
                        repoUrl
            in
            { sha = sha
            , shortSha = shortSha
            , message = firstLine
            , date = date
            , url = safeUrl
            }
        )
        (Decode.oneOf [ Decode.field "sha" Decode.string, Decode.succeed "" ])
        (Decode.oneOf [ Decode.at [ "commit", "message" ] Decode.string, Decode.succeed "(no message)" ])
        (Decode.oneOf
            [ Decode.at [ "commit", "committer", "date" ] Decode.string
            , Decode.field "created" Decode.string
            , Decode.succeed ""
            ]
        )
        (Decode.oneOf [ Decode.field "html_url" Decode.string, Decode.succeed "" ])



-- LANGUAGE COLORS & NORMALIZATION


langColor : String -> String
langColor name =
    case name of
        "Rust" ->
            "#c85a32"

        "Go" ->
            "#2b95b3"

        "Elm" ->
            "#4688b5"

        "Nix" ->
            "#5a78c8"

        "TypeScript" ->
            "#3178c6"

        "JavaScript" ->
            "#d4ae24"

        "Python" ->
            "#3f76a8"

        "Zig" ->
            "#e09020"

        "Shell" ->
            "#5e9647"

        "C" ->
            "#6d7a8c"

        "C++" ->
            "#c45478"

        "CSS" ->
            "#7c5ca8"

        "HTML" ->
            "#cf5c36"

        "Ruby" ->
            "#b53838"

        "Lua" ->
            "#4c5fb8"

        "Fluent" ->
            "#9c6b42"

        _ ->
            "#d48918"


normalizeLanguages : Dict String Int -> String -> List LangStat
normalizeLanguages rawDict fallbackLang =
    let
        entries =
            rawDict
                |> Dict.toList
                |> List.filter (\( _, b ) -> b > 0)
                |> List.sortBy (\( _, b ) -> -b)

        total =
            entries
                |> List.foldl (\( _, b ) acc -> acc + b) 0
    in
    if List.isEmpty entries || total <= 0 then
        if String.isEmpty fallbackLang then
            []

        else
            [ { name = fallbackLang
              , bytes = 1
              , pct = 0
              , color = langColor fallbackLang
              }
            ]

    else
        List.map
            (\( name, bytes ) ->
                { name = name
                , bytes = bytes
                , pct = round ((toFloat bytes / toFloat total) * 100)
                , color = langColor name
                }
            )
            entries



-- VIRTUAL FILESYSTEM & PATH RESOLUTION


trimTrailingSlash : String -> String
trimTrailingSlash path =
    if String.endsWith "/" path && String.length path > 1 then
        trimTrailingSlash (String.dropRight 1 path)

    else
        path


cwdPromptDir : Cwd -> String
cwdPromptDir cwd =
    case cwd of
        HomeDir ->
            "~"

        ProjectsDir ->
            "~/projects"

        ProjectDir slug ->
            "~/projects/" ++ slug


cwdFullPath : SiteMeta -> Cwd -> String
cwdFullPath site cwd =
    let
        base =
            trimTrailingSlash site.homeDir
    in
    case cwd of
        HomeDir ->
            base

        ProjectsDir ->
            base ++ "/projects"

        ProjectDir slug ->
            base ++ "/projects/" ++ slug


findProjectByName : List Project -> String -> Maybe Project
findProjectByName projects rawName =
    let
        q =
            String.toLower (String.trim rawName)
    in
    if String.isEmpty q then
        Nothing

    else
        let
            exactMatch =
                projects
                    |> List.filter
                        (\p ->
                            String.toLower p.slug == q
                                || String.toLower p.repo == q
                                || String.toLower p.title == q
                        )
                    |> List.head
        in
        case exactMatch of
            Just p ->
                Just p

            Nothing ->
                let
                    prefixMatches =
                        projects
                            |> List.filter
                                (\p ->
                                    String.startsWith q (String.toLower p.slug)
                                        || String.startsWith q (String.toLower p.title)
                                )
                in
                case prefixMatches of
                    [ single ] ->
                        Just single

                    _ ->
                        Nothing


cwdSegments : Cwd -> List String
cwdSegments cwd =
    case cwd of
        HomeDir ->
            []

        ProjectsDir ->
            [ "projects" ]

        ProjectDir slug ->
            [ "projects", slug ]


stepSegments : List String -> List String -> List String
stepSegments stack remaining =
    case remaining of
        [] ->
            stack

        "" :: rest ->
            stepSegments stack rest

        "." :: rest ->
            stepSegments stack rest

        ".." :: rest ->
            stepSegments (List.take (max 0 (List.length stack - 1)) stack) rest

        seg :: rest ->
            stepSegments (stack ++ [ seg ]) rest


resolvePath : SiteConfig -> Cwd -> List Project -> String -> ResolvedTarget
resolvePath cfg cwd projects rawInput =
    let
        trimmed =
            String.trim rawInput

        homeBase =
            trimTrailingSlash cfg.site.homeDir

        homeBaseSlash =
            homeBase ++ "/"

        fingerHome =
            if String.isEmpty cfg.finger.user then
                ""

            else
                "/home/" ++ cfg.finger.user

        fingerHomeSlash =
            if String.isEmpty fingerHome then
                ""

            else
                fingerHome ++ "/"
    in
    if String.isEmpty trimmed || trimmed == "." then
        case cwd of
            HomeDir ->
                TargetHome

            ProjectsDir ->
                TargetProjectsDir

            ProjectDir slug ->
                case findProjectByName projects slug of
                    Just p ->
                        TargetProject p

                    Nothing ->
                        TargetProjectsDir

    else if
        trimmed == "~"
            || trimmed == "~/"
            || trimmed == homeBase
            || trimmed == homeBaseSlash
            || (not (String.isEmpty fingerHome) && (trimmed == fingerHome || trimmed == fingerHomeSlash))
    then
        TargetHome

    else
        let
            ( startStack, relPath ) =
                if String.startsWith "~/" trimmed then
                    ( [], String.dropLeft 2 trimmed )

                else if String.startsWith homeBaseSlash trimmed then
                    ( [], String.dropLeft (String.length homeBaseSlash) trimmed )

                else if not (String.isEmpty fingerHomeSlash) && String.startsWith fingerHomeSlash trimmed then
                    ( [], String.dropLeft (String.length fingerHomeSlash) trimmed )

                else if String.startsWith "/" trimmed then
                    ( [], String.dropLeft 1 trimmed )

                else
                    ( cwdSegments cwd, trimmed )

            rawSegs =
                String.split "/" relPath

            normSegs =
                stepSegments startStack rawSegs

            lowerSegs =
                List.map String.toLower normSegs
        in
        case lowerSegs of
            [] ->
                TargetHome

            [ "projects" ] ->
                TargetProjectsDir

            [ "about" ] ->
                TargetAbout

            [ "about.txt" ] ->
                TargetAbout

            [ "whoami" ] ->
                TargetAbout

            [ "contact" ] ->
                TargetContact

            [ "contact.txt" ] ->
                TargetContact

            [ "projects", projName ] ->
                case findProjectByName projects projName of
                    Just p ->
                        TargetProject p

                    Nothing ->
                        TargetNotFound trimmed

            [ "projects", projName, "readme.md" ] ->
                case findProjectByName projects projName of
                    Just p ->
                        TargetProjectReadme p

                    Nothing ->
                        TargetNotFound trimmed

            [ "projects", projName, "readme" ] ->
                case findProjectByName projects projName of
                    Just p ->
                        TargetProjectReadme p

                    Nothing ->
                        TargetNotFound trimmed

            [ single ] ->
                case findProjectByName projects single of
                    Just p ->
                        TargetProject p

                    Nothing ->
                        TargetNotFound trimmed

            [ single, "readme.md" ] ->
                case findProjectByName projects single of
                    Just p ->
                        TargetProjectReadme p

                    Nothing ->
                        TargetNotFound trimmed

            [ single, "readme" ] ->
                case findProjectByName projects single of
                    Just p ->
                        TargetProjectReadme p

                    Nothing ->
                        TargetNotFound trimmed

            _ ->
                case findProjectByName projects trimmed of
                    Just p ->
                        TargetProject p

                    Nothing ->
                        TargetNotFound trimmed



-- TAB AUTOCOMPLETE


longestCommonPrefix : List String -> String
longestCommonPrefix list =
    case list of
        [] ->
            ""

        first :: rest ->
            List.foldl commonPrefixPair first rest


commonPrefixPair : String -> String -> String
commonPrefixPair a b =
    commonPrefixChars (String.toList a) (String.toList b) []
        |> List.reverse
        |> String.fromList


commonPrefixChars : List Char -> List Char -> List Char -> List Char
commonPrefixChars charsA charsB acc =
    case ( charsA, charsB ) of
        ( ca :: restA, cb :: restB ) ->
            if ca == cb then
                commonPrefixChars restA restB (ca :: acc)

            else
                acc

        _ ->
            acc


openTargetIds : SiteConfig -> List String
openTargetIds cfg =
    let
        linkIds =
            cfg.contact.links
                |> List.map (.id >> String.toLower)
                |> List.filter (not << String.isEmpty)

        repoIds =
            if String.isEmpty cfg.site.allReposUrl then
                []

            else
                [ "forge", "repos" ]

        emailIds =
            if hasEmail cfg then
                [ "email" ]

            else
                []
    in
    linkIds ++ repoIds ++ emailIds


candidatesForContext : SiteConfig -> Cwd -> List Project -> List String -> String -> List String
candidatesForContext cfg cwd projects prefixParts curLower =
    let
        projSlugs =
            List.map .slug projects

        projPrefixed =
            List.map (\s -> "projects/" ++ s) projSlugs
    in
    case prefixParts of
        [] ->
            allCommands

        [ cmdRaw ] ->
            let
                cmd =
                    String.toLower cmdRaw
            in
            if cmd == "git" then
                if String.startsWith "projects/" curLower then
                    projPrefixed

                else
                    [ "clone", "log", "open", "status" ]
                        ++ projSlugs
                        ++ projPrefixed

            else if cmd == "ls" then
                if String.startsWith "projects/" curLower then
                    projPrefixed

                else
                    let
                        cwdExtras =
                            case cwd of
                                ProjectDir _ ->
                                    [ "README.md", "about.txt", "contact.txt" ]

                                _ ->
                                    [ "about.txt", "contact.txt" ]
                    in
                    [ "projects/" ] ++ projSlugs ++ cwdExtras ++ projPrefixed

            else if cmd == "cd" then
                if String.startsWith "projects/" curLower then
                    projPrefixed

                else
                    [ "projects/" ] ++ projSlugs ++ [ "..", "~" ] ++ projPrefixed

            else if cmd == "cat" then
                if String.startsWith "projects/" curLower then
                    projPrefixed
                        ++ List.map (\s -> "projects/" ++ s ++ "/README.md") projSlugs

                else
                    let
                        readmeExtra =
                            case cwd of
                                ProjectDir _ ->
                                    [ "README.md" ]

                                _ ->
                                    []
                    in
                    readmeExtra
                        ++ projSlugs
                        ++ [ "about.txt", "contact.txt", "projects/" ]
                        ++ projPrefixed

            else if cmd == "open" then
                if String.startsWith "projects/" curLower then
                    projPrefixed

                else
                    projSlugs
                        ++ openTargetIds cfg
                        ++ [ "projects/" ]
                        ++ projPrefixed

            else if cmd == "finger" || cmd == "whois" then
                if String.isEmpty cfg.finger.user then
                    []

                else
                    [ cfg.finger.user ]

            else
                []

        [ firstRaw, secondRaw ] ->
            let
                first =
                    String.toLower firstRaw

                second =
                    String.toLower secondRaw
            in
            if first == "git" && List.member second [ "log", "clone", "open", "repo" ] then
                if String.startsWith "projects/" curLower || String.startsWith "p" curLower then
                    projPrefixed ++ [ "projects/" ]

                else
                    projSlugs ++ [ "projects/" ] ++ projPrefixed

            else
                []

        _ ->
            []


shouldAppendTrailingSpace : List String -> String -> Bool
shouldAppendTrailingSpace prefixParts match =
    if String.endsWith "/" match then
        False

    else
        case prefixParts of
            [] ->
                List.member match [ "cat", "cd", "finger", "git", "ls", "open", "whois" ]

            [ firstRaw ] ->
                String.toLower firstRaw == "git" && List.member match [ "log", "clone", "open", "repo" ]

            _ ->
                False


handleTabComplete : Model -> ( Model, Cmd Msg )
handleTabComplete model =
    case model.tabCycle of
        Just cycle ->
            let
                nextIdx =
                    modBy (List.length cycle.matches) (cycle.index + 1)

                chosen =
                    cycle.matches
                        |> List.drop nextIdx
                        |> List.head
                        |> Maybe.withDefault ""

                newInput =
                    String.left maxInputLen (cycle.baseInput ++ chosen)
            in
            ( { model
                | input = newInput
                , tabCycle = Just { cycle | index = nextIdx }
              }
            , Cmd.none
            )

        Nothing ->
            let
                raw =
                    model.input

                trailingSpace =
                    String.endsWith " " raw

                trimmedStart =
                    String.trimLeft raw

                words =
                    if String.isEmpty trimmedStart then
                        []

                    else
                        String.words trimmedStart

                ( prefixParts, cur ) =
                    if trailingSpace then
                        ( words, "" )

                    else
                        case List.reverse words of
                            [] ->
                                ( [], "" )

                            last :: revRest ->
                                ( List.reverse revRest, last )

                curLower =
                    String.toLower cur

                candidates =
                    candidatesForContext model.config model.cwd model.projects prefixParts curLower

                matches =
                    candidates
                        |> List.filter (\c -> String.startsWith curLower (String.toLower c))

                base =
                    if List.isEmpty prefixParts then
                        ""

                    else
                        String.join " " prefixParts ++ " "
            in
            case matches of
                [] ->
                    ( model, Cmd.none )

                [ single ] ->
                    let
                        suffix =
                            if shouldAppendTrailingSpace prefixParts single then
                                " "

                            else
                                ""

                        newInput =
                            String.left maxInputLen (base ++ single ++ suffix)
                    in
                    ( { model | input = newInput, tabCycle = Nothing }, Cmd.none )

                _ ->
                    let
                        lowerMatches =
                            List.map String.toLower matches

                        lcpLower =
                            longestCommonPrefix lowerMatches
                    in
                    if String.length lcpLower > String.length curLower then
                        let
                            firstMatch =
                                List.head matches |> Maybe.withDefault lcpLower

                            casedPrefix =
                                String.left (String.length lcpLower) firstMatch

                            newInput =
                                String.left maxInputLen (base ++ casedPrefix)
                        in
                        ( { model | input = newInput, tabCycle = Nothing }, Cmd.none )

                    else
                        let
                            firstChoice =
                                List.head matches |> Maybe.withDefault cur

                            newInput =
                                String.left maxInputLen (base ++ firstChoice)
                        in
                        ( { model
                            | input = newInput
                            , tabCycle =
                                Just
                                    { baseInput = base
                                    , matches = matches
                                    , index = 0
                                    }
                          }
                        , Cmd.none
                        )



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


externalLinkInfo : SiteConfig -> String -> Maybe { label : String, url : String }
externalLinkInfo cfg key =
    let
        lower =
            String.toLower key

        contactMatch =
            cfg.contact.links
                |> List.filter (\l -> String.toLower l.id == lower || String.toLower l.label == lower)
                |> List.head
                |> Maybe.map (\l -> { label = l.label, url = l.url })
    in
    case contactMatch of
        Just found ->
            Just found

        Nothing ->
            if not (String.isEmpty cfg.site.allReposUrl) && (lower == "repos" || lower == "forge") then
                Just { label = "Repositories", url = cfg.site.allReposUrl }

            else
                Nothing


projectSlugHints : List Project -> ( String, String, String )
projectSlugHints projects =
    let
        slugs =
            List.map .slug projects

        first =
            List.head slugs |> Maybe.withDefault "project"

        second =
            slugs |> List.drop 1 |> List.head |> Maybe.withDefault first

        last =
            slugs |> List.reverse |> List.head |> Maybe.withDefault first
    in
    ( first, second, last )


formatSlugList : List Project -> String
formatSlugList projects =
    case List.map .slug projects of
        [] ->
            "ls projects"

        [ single ] ->
            single

        [ a, b ] ->
            a ++ " or " ++ b

        many ->
            let
                rev =
                    List.reverse many

                lastItem =
                    List.head rev |> Maybe.withDefault ""

                initItems =
                    List.reverse (List.drop 1 rev)
            in
            String.join ", " initItems ++ ", or " ++ lastItem


openUsageText : SiteConfig -> String
openUsageText cfg =
    let
        parts =
            "project"
                :: List.map (.id >> String.toLower) cfg.contact.links
                ++ (if String.isEmpty cfg.site.allReposUrl then
                        []

                    else
                        [ "repos" ]
                   )
                ++ (if hasEmail cfg then
                        [ "email" ]

                    else
                        []
                   )
    in
    "usage: open <" ++ String.join "|" parts ++ ">"


openTargetHintList : SiteConfig -> String
openTargetHintList cfg =
    let
        parts =
            "a project name"
                :: List.map (.id >> String.toLower) cfg.contact.links
                ++ (if String.isEmpty cfg.site.allReposUrl then
                        []

                    else
                        [ "repos" ]
                   )
                ++ (if hasEmail cfg then
                        [ "email" ]

                    else
                        []
                   )
    in
    case List.reverse parts of
        [] ->
            "a project name"

        [ single ] ->
            single

        lastItem :: revInit ->
            String.join ", " (List.reverse revInit) ++ ", or " ++ lastItem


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
                in
                ( { m2 | isFocused = False }
                , Cmd.batch
                    [ sendBlurCmd
                    , sendScrollBottomCmd
                    , sendStartPinballCmd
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


parseShellArgs : String -> List String
parseShellArgs input =
    let
        step chars inQuote escaped current hasToken acc =
            case chars of
                [] ->
                    if hasToken then
                        List.reverse (String.fromList (List.reverse current) :: acc)

                    else
                        List.reverse acc

                c :: rest ->
                    if escaped then
                        let
                            unescaped =
                                if c == 'n' then
                                    '\n'

                                else
                                    c
                        in
                        step rest inQuote False (unescaped :: current) True acc

                    else
                        case inQuote of
                            Just q ->
                                if c == '\\' && q == '"' then
                                    step rest inQuote True current True acc

                                else if c == q then
                                    step rest Nothing False current True acc

                                else
                                    step rest inQuote False (c :: current) True acc

                            Nothing ->
                                if c == '\\' then
                                    step rest Nothing True current True acc

                                else if c == '"' || c == '\'' then
                                    step rest (Just c) False current True acc

                                else if c == ' ' || c == '\t' then
                                    if hasToken then
                                        step rest Nothing False [] False (String.fromList (List.reverse current) :: acc)

                                    else
                                        step rest Nothing False [] False acc

                                else
                                    step rest Nothing False (c :: current) True acc
    in
    step (String.toList input) Nothing False [] False []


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



-- PORTS HELPERS


sendCopyCmd : String -> String -> Cmd Msg
sendCopyCmd key textVal =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "copy" )
            , ( "key", Encode.string key )
            , ( "text", Encode.string textVal )
            ]
        )


sendOpenUrlCmd : String -> Cmd Msg
sendOpenUrlCmd url =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "openUrl" )
            , ( "url", Encode.string url )
            ]
        )


sendFocusCmd : Bool -> Cmd Msg
sendFocusCmd scroll =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "focusInput" )
            , ( "scroll", Encode.bool scroll )
            ]
        )


sendBlurCmd : Cmd Msg
sendBlurCmd =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "blurInput" ) ]
        )


sendScrollBottomCmd : Cmd Msg
sendScrollBottomCmd =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "scrollBottom" ) ]
        )


sendScrollTopCmd : Cmd Msg
sendScrollTopCmd =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "scrollTop" ) ]
        )


sendStartPinballCmd : Cmd Msg
sendStartPinballCmd =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "startPinball" ) ]
        )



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
            if m2.bootState == BootDone then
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



-- FORMATTING & DATE HELPERS


safeHref : String -> String -> String
safeHref url fallback =
    if
        String.startsWith "https://" url
            || String.startsWith "http://" url
            || (String.startsWith "/" url && not (String.startsWith "//" url))
            || String.startsWith "mailto:" url
    then
        url

    else
        fallback


safeAvatarUrl : String -> String
safeAvatarUrl raw =
    let
        url =
            String.trim raw
    in
    if
        String.startsWith "https://" url
            || String.startsWith "http://" url
            || (String.startsWith "/" url && not (String.startsWith "//" url))
            || (not (String.isEmpty url) && not (String.startsWith "//" url) && not (String.contains ":" url))
    then
        url

    else
        ""


isExternalUrl : String -> Bool
isExternalUrl url =
    String.startsWith "https://" url || String.startsWith "http://" url


formatStatParts : Int -> Project -> List String
formatStatParts nowMs proj =
    let
        commitPart =
            case proj.commits of
                Just c ->
                    if c > 0 then
                        [ String.fromInt c ++ (if c == 1 then " commit" else " commits") ]

                    else
                        []

                Nothing ->
                    []

        tagPart =
            case proj.tags of
                Just t ->
                    if t > 0 then
                        [ String.fromInt t ++ (if t == 1 then " tag" else " tags") ]

                    else
                        []

                Nothing ->
                    []

        starPart =
            if proj.stars > 0 then
                [ "\u{2605} " ++ String.fromInt proj.stars ]

            else
                []

        forkPart =
            if proj.forks > 0 then
                [ String.fromInt proj.forks ++ (if proj.forks == 1 then " fork" else " forks") ]

            else
                []

        pushPart =
            case proj.pushedAt of
                Just iso ->
                    let
                        ago =
                            relativeTime nowMs iso
                    in
                    if String.isEmpty ago then
                        []

                    else
                        [ "pushed " ++ ago ]

                Nothing ->
                    []
    in
    commitPart ++ tagPart ++ starPart ++ forkPart ++ pushPart


relativeTime : Int -> String -> String
relativeTime nowMs iso =
    case parseIsoToMillis iso of
        Nothing ->
            ""

        Just tsMs ->
            if nowMs <= 0 then
                ""

            else
                let
                    secs =
                        max 0 ((nowMs - tsMs) // 1000)
                in
                if secs < 60 then
                    "just now"

                else if secs < 3600 then
                    String.fromInt (secs // 60) ++ "m ago"

                else if secs < 86400 then
                    String.fromInt (secs // 3600) ++ "h ago"

                else if secs < 2592000 then
                    String.fromInt (secs // 86400) ++ "d ago"

                else if secs < 31536000 then
                    String.fromInt (secs // 2592000) ++ "mo ago"

                else
                    String.fromInt (secs // 31536000) ++ "y ago"


parseIsoToMillis : String -> Maybe Int
parseIsoToMillis iso =
    let
        trimmed =
            String.trim iso
    in
    if String.length trimmed < 19 then
        Nothing

    else
        let
            yearM =
                String.slice 0 4 trimmed |> String.toInt

            monthM =
                String.slice 5 7 trimmed |> String.toInt

            dayM =
                String.slice 8 10 trimmed |> String.toInt

            hourM =
                String.slice 11 13 trimmed |> String.toInt

            minM =
                String.slice 14 16 trimmed |> String.toInt

            secM =
                String.slice 17 19 trimmed |> String.toInt

            tzPart =
                String.dropLeft 19 trimmed

            tzOffsetSecs =
                parseTzOffsetSecs tzPart
        in
        case ( yearM, monthM, dayM ) of
            ( Just y, Just m, Just d ) ->
                case ( hourM, minM, secM ) of
                    ( Just hr, Just mn, Just sc ) ->
                        let
                            days =
                                daysSinceEpoch y m d

                            utcSecs =
                                (days * 86400) + (hr * 3600) + (mn * 60) + sc - tzOffsetSecs
                        in
                        Just (utcSecs * 1000)

                    _ ->
                        Nothing

            _ ->
                Nothing


parseTzOffsetSecs : String -> Int
parseTzOffsetSecs tzRaw =
    let
        tz =
            if String.startsWith "." tzRaw then
                -- Drop fractional seconds before reading offset.
                let
                    afterDot =
                        String.dropLeft 1 tzRaw
                in
                afterDot
                    |> String.toList
                    |> dropDigits
                    |> String.fromList

            else
                tzRaw
    in
    if String.startsWith "+" tz && String.length tz >= 6 then
        let
            h =
                String.slice 1 3 tz |> String.toInt |> Maybe.withDefault 0

            m =
                String.slice 4 6 tz |> String.toInt |> Maybe.withDefault 0
        in
        (h * 3600) + (m * 60)

    else if String.startsWith "-" tz && String.length tz >= 6 then
        let
            h =
                String.slice 1 3 tz |> String.toInt |> Maybe.withDefault 0

            m =
                String.slice 4 6 tz |> String.toInt |> Maybe.withDefault 0
        in
        -((h * 3600) + (m * 60))

    else
        0


dropDigits : List Char -> List Char
dropDigits chars =
    case chars of
        c :: rest ->
            if Char.isDigit c then
                dropDigits rest

            else
                chars

        [] ->
            []


daysSinceEpoch : Int -> Int -> Int -> Int
daysSinceEpoch year month day =
    let
        y =
            if month <= 2 then
                year - 1

            else
                year

        era =
            (if y >= 0 then
                y

             else
                y - 399
            )
                // 400

        yoe =
            y - era * 400

        mAdj =
            if month > 2 then
                month - 3

            else
                month + 9

        doy =
            (153 * mAdj + 2) // 5 + day - 1

        doe =
            yoe * 365 + (yoe // 4) - (yoe // 100) + doy
    in
    era * 146097 + doe - 719468



-- VIEW


view : Model -> Browser.Document Msg
view model =
    { title = model.config.site.title
    , body = [ viewViewport model ]
    }


viewViewport : Model -> Html Msg
viewViewport model =
    div [ class "term-home", id "term-viewport" ]
        [ node "pinball-stage" [ class "pinball-stage", id "pinball-stage" ] []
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
                ++ [ div [ class "contact-row" ] (emailGroupNodes ++ linkNavNodes) ]
            )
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
