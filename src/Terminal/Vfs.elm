module Terminal.Vfs exposing
    ( cwdFullPath
    , handleTabComplete
    , resolvePath
    )

import SiteConfig exposing (SiteConfig, SiteMeta)
import Types
    exposing
        ( Model
        , Msg
        , ResolvedTarget(..)
        , allCommands
        , hasEmail
        , maxInputLen
        )



-- VIRTUAL FILESYSTEM & PATH RESOLUTION


trimTrailingSlash : String -> String
trimTrailingSlash path =
    if String.endsWith "/" path && String.length path > 1 then
        trimTrailingSlash (String.dropRight 1 path)

    else
        path


cwdFullPath : SiteMeta -> String
cwdFullPath site =
    trimTrailingSlash site.homeDir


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


resolvePath : SiteConfig -> String -> ResolvedTarget
resolvePath cfg rawInput =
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
        TargetHome

    else if
        trimmed
            == "~"
            || trimmed
            == "~/"
            || trimmed
            == homeBase
            || trimmed
            == homeBaseSlash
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
                    ( [], trimmed )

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

            _ ->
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


candidatesForContext : SiteConfig -> List String -> List String
candidatesForContext cfg prefixParts =
    case prefixParts of
        [] ->
            allCommands

        [ cmdRaw ] ->
            let
                cmd =
                    String.toLower cmdRaw
            in
            if cmd == "git" then
                [ "status" ]

            else if cmd == "ls" || cmd == "cat" then
                [ "about.txt", "contact.txt" ]

            else if cmd == "cd" then
                [ "..", "~" ]

            else if cmd == "open" then
                openTargetIds cfg

            else if cmd == "finger" || cmd == "whois" then
                if String.isEmpty cfg.finger.user then
                    []

                else
                    [ cfg.finger.user ]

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
                    candidatesForContext model.config prefixParts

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
