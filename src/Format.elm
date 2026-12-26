module Format exposing
    ( externalLinkInfo
    , isExternalUrl
    , openTargetHintList
    , openUsageText
    , parseShellArgs
    , safeAvatarUrl
    , safeHref
    )

import SiteConfig exposing (SiteConfig)
import Types exposing (hasEmail)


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


openUsageText : SiteConfig -> String
openUsageText cfg =
    let
        parts =
            List.map (.id >> String.toLower) cfg.contact.links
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
            List.map (.id >> String.toLower) cfg.contact.links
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
            "a link"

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
