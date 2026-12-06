module Api exposing
    ( fetchGitLogCmd
    , fetchProjectCmds
    , fetchTotalRepos
    )

import Dict exposing (Dict)
import Format exposing (safeHref)
import Http
import Json.Decode as Decode exposing (Decoder)
import SiteConfig exposing (GitForge(..))
import Types exposing (CommitCountPayload, CommitInfo, Msg(..), Project, RepoMetaPayload)


-- HTTP & API HYDRATION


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
