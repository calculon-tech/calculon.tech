module SiteConfig exposing
    ( AvatarConfig(..)
    , ContactConfig
    , ContactLink
    , FingerConfig
    , SiteConfig
    , SiteMeta
    , StatusLink
    , decodeConfig
    , defaultConfig
    , fingerIntroPlain
    )

import Json.Decode as Decode exposing (Decoder)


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


type alias SiteConfig =
    { site : SiteMeta
    , finger : FingerConfig
    , contact : ContactConfig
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
    , startupCommands = [ "help" ]
    }


fingerIntroPlain : FingerConfig -> String
fingerIntroPlain finger =
    finger.introPrefix ++ finger.introName ++ finger.introSuffix


decodeConfig : Decode.Value -> SiteConfig
decodeConfig rawValue =
    Decode.decodeValue configDecoder rawValue
        |> Result.withDefault defaultConfig


configDecoder : Decoder SiteConfig
configDecoder =
    Decode.map4 SiteConfig
        (optionalField "site" siteMetaDecoder defaultSiteMeta)
        (optionalField "finger" fingerDecoder defaultFingerConfig)
        (optionalField "contact" contactDecoder defaultContactConfig)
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
