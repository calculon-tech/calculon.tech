module Format exposing
    ( externalLinkInfo
    , formatSlugList
    , formatStatParts
    , isExternalUrl
    , langColor
    , normalizeLanguages
    , openTargetHintList
    , openUsageText
    , parseShellArgs
    , projectSlugHints
    , relativeTime
    , safeAvatarUrl
    , safeHref
    )

import Dict exposing (Dict)
import SiteConfig exposing (SiteConfig)
import Types exposing (LangStat, Project, hasEmail)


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



-- COMMAND HINTS & PARSING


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
