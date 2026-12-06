module SiteConfig exposing
    ( AvatarConfig(..)
    , ContactConfig
    , ContactLink
    , FingerConfig
    , GitForge(..)
    , GitProjectConfig
    , SiteConfig
    , SiteMeta
    , StatusLink
    , decodeConfig
    , defaultConfig
    , fingerIntroPlain
    , parseGitUrl
    )

import Json.Decode as Decode exposing (Decoder)
import Url


type alias StatusLink =
    { label : String
    , url : String
    }


type alias SiteMeta =
    { title : String
    , promptUser : String
    , promptHost : String
    , homeDir : String
    , brand : String
    , author : String
    , allReposUrl : String
    , forgeApiBase : String
    , statusLinks : List StatusLink
    }


type AvatarConfig
    = NoAvatar
    | InlineSvgAvatar { svg : String, alt : String }
    | ImageAvatar { url : String, alt : String }


type alias FingerConfig =
    { user : String
    , heading : String
    , badge : String
    , introPrefix : String
    , introName : String
    , introSuffix : String
    , avatar : AvatarConfig
    }


type alias ContactLink =
    { id : String
    , label : String
    , url : String
    }


type alias ContactConfig =
    { blurb : String
    , emailUser : String
    , emailDomain : String
    , links : List ContactLink
    }


type GitForge
    = Forgejo { origin : String, owner : String, repo : String, isSameOrigin : Bool }
    | GitHub { owner : String, repo : String }
    | GenericGit { url : String, slug : String }


type alias GitProjectConfig =
    { gitUrl : String
    , forge : GitForge
    , slug : String
    , title : String
    , repo : String
    , repoUrl : String
    , cloneUrl : String
    , url : String
    , cta : String
    , hasCustomCta : Bool
    , description : String
    , readmeSummary : String
    , primaryLang : String
    }


type alias SiteConfig =
    { site : SiteMeta
    , finger : FingerConfig
    , contact : ContactConfig
    , projects : List GitProjectConfig
    , startupCommands : List String
    }


defaultSiteMeta : SiteMeta
defaultSiteMeta =
    { title = "Terminal Portfolio"
    , promptUser = "guest"
    , promptHost = "localhost"
    , homeDir = "/home/guest"
    , brand = "Terminal"
    , author = ""
    , allReposUrl = ""
    , forgeApiBase = "/api/v1"
    , statusLinks = []
    }


defaultFingerConfig : FingerConfig
defaultFingerConfig =
    { user = "me"
    , heading = "Terminal"
    , badge = ""
    , introPrefix = ""
    , introName = ""
    , introSuffix = ""
    , avatar = NoAvatar
    }


defaultContactConfig : ContactConfig
defaultContactConfig =
    { blurb = ""
    , emailUser = ""
    , emailDomain = ""
    , links = []
    }


defaultConfig : SiteConfig
defaultConfig =
    { site = defaultSiteMeta
    , finger = defaultFingerConfig
    , contact = defaultContactConfig
    , projects = []
    , startupCommands = [ "help" ]
    }


fingerIntroPlain : FingerConfig -> String
fingerIntroPlain finger =
    finger.introPrefix ++ finger.introName ++ finger.introSuffix


decodeConfig : String -> Decode.Value -> SiteConfig
decodeConfig siteOrigin rawValue =
    Decode.decodeValue (configDecoder siteOrigin) rawValue
        |> Result.withDefault defaultConfig


configDecoder : String -> Decoder SiteConfig
configDecoder siteOrigin =
    Decode.map5 SiteConfig
        (optionalField "site" siteMetaDecoder defaultSiteMeta)
        (optionalField "finger" fingerDecoder defaultFingerConfig)
        (optionalField "contact" contactDecoder defaultContactConfig)
        (optionalField "projects" (Decode.list (projectDecoder siteOrigin)) [])
        (optionalField "startupCommands" (Decode.list Decode.string) [ "help" ])


optionalField : String -> Decoder a -> a -> Decoder a
optionalField fieldName decoder fallback =
    Decode.oneOf
        [ Decode.field fieldName (Decode.nullable decoder)
            |> Decode.map (Maybe.withDefault fallback)
        , Decode.succeed fallback
        ]


optionalString : String -> String -> Decoder String
optionalString fieldName fallback =
    optionalField fieldName Decode.string fallback


optionalMaybeString : String -> Decoder (Maybe String)
optionalMaybeString fieldName =
    Decode.oneOf
        [ Decode.field fieldName (Decode.nullable Decode.string)
            |> Decode.map (Maybe.andThen nonEmptyTrimmed)
        , Decode.succeed Nothing
        ]


nonEmptyTrimmed : String -> Maybe String
nonEmptyTrimmed s =
    let
        t =
            String.trim s
    in
    if String.isEmpty t then
        Nothing

    else
        Just t


statusLinkDecoder : Decoder StatusLink
statusLinkDecoder =
    Decode.map2 StatusLink
        (Decode.field "label" Decode.string)
        (Decode.field "url" Decode.string)


siteMetaDecoder : Decoder SiteMeta
siteMetaDecoder =
    Decode.succeed SiteMeta
        |> andMap (optionalString "title" defaultSiteMeta.title)
        |> andMap (optionalString "promptUser" defaultSiteMeta.promptUser |> Decode.map (fallbackIfBlank defaultSiteMeta.promptUser))
        |> andMap (optionalString "promptHost" defaultSiteMeta.promptHost |> Decode.map (fallbackIfBlank defaultSiteMeta.promptHost))
        |> andMap (optionalString "homeDir" defaultSiteMeta.homeDir |> Decode.map (fallbackIfBlank defaultSiteMeta.homeDir))
        |> andMap (optionalString "brand" defaultSiteMeta.brand)
        |> andMap (optionalString "author" defaultSiteMeta.author)
        |> andMap (optionalString "allReposUrl" defaultSiteMeta.allReposUrl)
        |> andMap (optionalString "forgeApiBase" defaultSiteMeta.forgeApiBase |> Decode.map String.trim)
        |> andMap (optionalField "statusLinks" (Decode.list statusLinkDecoder) [])


fingerDecoder : Decoder FingerConfig
fingerDecoder =
    Decode.succeed
        (\user heading badge introPrefix introName introSuffix maybeAvatar maybeAvatarSvg maybeAvatarAlt ->
            let
                alt =
                    case maybeAvatarAlt of
                        Just lbl ->
                            lbl

                        Nothing ->
                            if String.isEmpty heading then
                                "Avatar"

                            else
                                heading

                avatar =
                    case maybeAvatarSvg of
                        Just svgMarkup ->
                            InlineSvgAvatar { svg = svgMarkup, alt = alt }

                        Nothing ->
                            case maybeAvatar of
                                Just url ->
                                    ImageAvatar { url = url, alt = alt }

                                Nothing ->
                                    NoAvatar
            in
            { user = user
            , heading = heading
            , badge = badge
            , introPrefix = introPrefix
            , introName = introName
            , introSuffix = introSuffix
            , avatar = avatar
            }
        )
        |> andMap (optionalString "user" defaultFingerConfig.user |> Decode.map String.trim)
        |> andMap (optionalString "heading" defaultFingerConfig.heading)
        |> andMap (optionalString "badge" defaultFingerConfig.badge)
        |> andMap (optionalString "introPrefix" defaultFingerConfig.introPrefix)
        |> andMap (optionalString "introName" defaultFingerConfig.introName)
        |> andMap (optionalString "introSuffix" defaultFingerConfig.introSuffix)
        |> andMap (optionalMaybeString "avatar")
        |> andMap (optionalMaybeString "avatarSvg")
        |> andMap (optionalMaybeString "avatarAlt")


contactLinkDecoder : Decoder ContactLink
contactLinkDecoder =
    Decode.map3 ContactLink
        (Decode.field "id" Decode.string |> Decode.map String.trim)
        (Decode.field "label" Decode.string)
        (Decode.field "url" Decode.string)


contactDecoder : Decoder ContactConfig
contactDecoder =
    Decode.map4 ContactConfig
        (Decode.oneOf
            [ Decode.field "blurb" Decode.string
            , Decode.field "heading" Decode.string
            , Decode.succeed ""
            ]
        )
        (optionalString "emailUser" "" |> Decode.map String.trim)
        (optionalString "emailDomain" "" |> Decode.map String.trim)
        (optionalField "links" (Decode.list contactLinkDecoder) [])


projectDecoder : String -> Decoder GitProjectConfig
projectDecoder siteOrigin =
    Decode.succeed (buildGitProject siteOrigin)
        |> andMap (Decode.field "gitUrl" Decode.string)
        |> andMap (optionalMaybeString "forge")
        |> andMap (optionalMaybeString "slug")
        |> andMap (optionalMaybeString "title")
        |> andMap (optionalMaybeString "url")
        |> andMap (optionalMaybeString "cta")
        |> andMap (optionalMaybeString "description")
        |> andMap (optionalMaybeString "readmeSummary")
        |> andMap (optionalMaybeString "primaryLang")


andMap : Decoder a -> Decoder (a -> b) -> Decoder b
andMap =
    Decode.map2 (|>)


fallbackIfBlank : String -> String -> String
fallbackIfBlank fallback raw =
    let
        t =
            String.trim raw
    in
    if String.isEmpty t then
        fallback

    else
        t


buildGitProject :
    String
    -> String
    -> Maybe String
    -> Maybe String
    -> Maybe String
    -> Maybe String
    -> Maybe String
    -> Maybe String
    -> Maybe String
    -> Maybe String
    -> GitProjectConfig
buildGitProject siteOrigin rawGitUrl maybeForge maybeSlug maybeTitle maybeUrl maybeCta maybeDesc maybeReadme maybePrimaryLang =
    let
        trimmedGitUrl =
            String.trim rawGitUrl

        forge =
            parseGitUrl siteOrigin maybeForge trimmedGitUrl

        derivedSlug =
            case forge of
                Forgejo info ->
                    info.repo

                GitHub info ->
                    info.repo

                GenericGit info ->
                    info.slug

        slug =
            Maybe.withDefault derivedSlug maybeSlug

        title =
            Maybe.withDefault (titleFromSlug slug) maybeTitle

        repo =
            case forge of
                Forgejo info ->
                    info.owner ++ "/" ++ info.repo

                GitHub info ->
                    info.owner ++ "/" ++ info.repo

                GenericGit info ->
                    displayRepoFromUrl info.url info.slug

        repoUrl =
            case forge of
                Forgejo info ->
                    if info.isSameOrigin then
                        "/" ++ info.owner ++ "/" ++ info.repo

                    else
                        info.origin ++ "/" ++ info.owner ++ "/" ++ info.repo

                GitHub info ->
                    "https://github.com/" ++ info.owner ++ "/" ++ info.repo

                GenericGit info ->
                    stripGitSuffix (stripTrailingSlashes info.url)

        cloneUrl =
            case forge of
                Forgejo info ->
                    if info.isSameOrigin then
                        if String.startsWith "http://" trimmedGitUrl || String.startsWith "https://" trimmedGitUrl then
                            ensureGitSuffix (stripTrailingSlashes trimmedGitUrl)

                        else
                            let
                                cleanOrigin =
                                    stripTrailingSlashes (String.trim siteOrigin)
                            in
                            if String.isEmpty cleanOrigin then
                                "/" ++ info.owner ++ "/" ++ info.repo ++ ".git"

                            else
                                cleanOrigin ++ "/" ++ info.owner ++ "/" ++ info.repo ++ ".git"

                    else
                        info.origin ++ "/" ++ info.owner ++ "/" ++ info.repo ++ ".git"

                GitHub info ->
                    "https://github.com/" ++ info.owner ++ "/" ++ info.repo ++ ".git"

                GenericGit info ->
                    info.url

        url =
            Maybe.withDefault "" maybeUrl

        ( cta, hasCustomCta ) =
            case maybeCta of
                Just customCta ->
                    ( customCta, True )

                Nothing ->
                    if String.isEmpty url then
                        ( "Source", False )

                    else
                        ( "Live", False )
    in
    { gitUrl = trimmedGitUrl
    , forge = forge
    , slug = slug
    , title = title
    , repo = repo
    , repoUrl = repoUrl
    , cloneUrl = cloneUrl
    , url = url
    , cta = cta
    , hasCustomCta = hasCustomCta
    , description = Maybe.withDefault "" maybeDesc
    , readmeSummary = Maybe.withDefault "" maybeReadme
    , primaryLang = Maybe.withDefault "" maybePrimaryLang
    }


parseGitUrl : String -> Maybe String -> String -> GitForge
parseGitUrl siteOrigin maybeForge rawGitUrl =
    let
        trimmed =
            String.trim rawGitUrl

        cleaned =
            trimmed
                |> stripTrailingSlashes
                |> stripGitSuffix
                |> stripTrailingSlashes

        hint =
            Maybe.map (String.toLower << String.trim) maybeForge

        genericFallback =
            GenericGit
                { url = trimmed
                , slug = deriveSlugFromUrl cleaned
                }
    in
    if hint == Just "generic" then
        genericFallback

    else if String.startsWith "/" cleaned && not (String.startsWith "//" cleaned) then
        case pathSegments cleaned of
            [ owner, repo ] ->
                if hint == Just "github" then
                    GitHub { owner = owner, repo = repo }

                else
                    Forgejo
                        { origin = ""
                        , owner = owner
                        , repo = repo
                        , isSameOrigin = True
                        }

            _ ->
                genericFallback

    else
        case Url.fromString cleaned of
            Nothing ->
                genericFallback

            Just parsed ->
                let
                    origin =
                        urlOrigin parsed

                    hostLower =
                        String.toLower parsed.host

                    isSame =
                        sameOrigin origin siteOrigin
                in
                case pathSegments parsed.path of
                    [ owner, repo ] ->
                        case hint of
                            Just "github" ->
                                GitHub { owner = owner, repo = repo }

                            Just "forgejo" ->
                                Forgejo
                                    { origin =
                                        if isSame then
                                            ""

                                        else
                                            origin
                                    , owner = owner
                                    , repo = repo
                                    , isSameOrigin = isSame
                                    }

                            _ ->
                                if hostLower == "github.com" then
                                    GitHub { owner = owner, repo = repo }

                                else if isSame then
                                    Forgejo
                                        { origin = ""
                                        , owner = owner
                                        , repo = repo
                                        , isSameOrigin = True
                                        }

                                else if String.startsWith "~" owner then
                                    -- SourceHut-style ~user paths are not Forgejo/Gitea APIs.
                                    genericFallback

                                else
                                    Forgejo
                                        { origin = origin
                                        , owner = owner
                                        , repo = repo
                                        , isSameOrigin = False
                                        }

                    _ ->
                        genericFallback


urlOrigin : Url.Url -> String
urlOrigin parsed =
    let
        proto =
            case parsed.protocol of
                Url.Http ->
                    "http://"

                Url.Https ->
                    "https://"

        portStr =
            case parsed.port_ of
                Just p ->
                    ":" ++ String.fromInt p

                Nothing ->
                    ""
    in
    proto ++ String.toLower parsed.host ++ portStr


sameOrigin : String -> String -> Bool
sameOrigin a b =
    case ( Url.fromString (String.trim a), Url.fromString (String.trim b) ) of
        ( Just ua, Just ub ) ->
            urlOrigin ua == urlOrigin ub

        _ ->
            False


pathSegments : String -> List String
pathSegments path =
    path
        |> String.split "/"
        |> List.filter (not << String.isEmpty)


stripTrailingSlashes : String -> String
stripTrailingSlashes str =
    if String.endsWith "/" str && String.length str > 1 then
        stripTrailingSlashes (String.dropRight 1 str)

    else
        str


stripGitSuffix : String -> String
stripGitSuffix str =
    if String.endsWith ".git" (String.toLower str) then
        String.dropRight 4 str

    else
        str


ensureGitSuffix : String -> String
ensureGitSuffix str =
    if String.endsWith ".git" (String.toLower str) then
        str

    else
        str ++ ".git"


deriveSlugFromUrl : String -> String
deriveSlugFromUrl cleaned =
    let
        -- Split on both '/' and ':' to handle SCP-style git@host:owner/repo URLs.
        parts =
            cleaned
                |> String.replace ":" "/"
                |> String.split "/"
                |> List.filter (not << String.isEmpty)
    in
    parts
        |> List.reverse
        |> List.head
        |> Maybe.map stripGitSuffix
        |> Maybe.andThen nonEmptyTrimmed
        |> Maybe.withDefault "project"


displayRepoFromUrl : String -> String -> String
displayRepoFromUrl rawUrl fallbackSlug =
    let
        cleaned =
            rawUrl
                |> String.trim
                |> stripTrailingSlashes
                |> stripGitSuffix
    in
    case Url.fromString cleaned of
        Just parsed ->
            let
                segs =
                    pathSegments parsed.path
            in
            if List.isEmpty segs then
                parsed.host

            else
                parsed.host ++ "/" ++ String.join "/" segs

        Nothing ->
            fallbackSlug


titleFromSlug : String -> String
titleFromSlug slug =
    let
        words =
            slug
                |> String.replace "_" "-"
                |> String.split "-"
                |> List.filter (not << String.isEmpty)
                |> List.map capitalizeWord
    in
    if List.isEmpty words then
        "Project"

    else
        String.join " " words


capitalizeWord : String -> String
capitalizeWord word =
    case String.uncons word of
        Just ( first, rest ) ->
            String.cons (Char.toUpper first) rest

        Nothing ->
            ""
