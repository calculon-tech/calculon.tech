module Api exposing (fetchTotalRepos)

import Dict exposing (Dict)
import Http
import Types exposing (Msg(..))


fetchTotalRepos : String -> Cmd Msg
fetchTotalRepos apiBase =
    Http.get
        { url = apiBase ++ "/repos/search?limit=1"
        , expect = expectCountHeader GotTotalRepos
        }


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
