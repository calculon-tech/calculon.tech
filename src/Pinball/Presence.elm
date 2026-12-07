module Pinball.Presence exposing
    ( fetchLivePlayers
    , presenceApiUrl
    , presenceStreamUrl
    , sendPresence
    )

import Http
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Pinball.Types exposing (Msg(..))


presenceApiUrl : String -> String
presenceApiUrl siteOrigin =
    let
        clean =
            siteOrigin
                |> String.trim
                |> String.toLower
                |> (\s ->
                        if String.endsWith "/" s then
                            String.dropRight 1 s

                        else
                            s
                   )
    in
    if String.endsWith ".pages.dev" clean then
        "https://calculon.tech/home/api/presence"

    else
        "/home/api/presence"


presenceStreamUrl : String -> String
presenceStreamUrl siteOrigin =
    presenceApiUrl siteOrigin ++ "/stream"


decodeLivePlayers : Decoder Int
decodeLivePlayers =
    Decode.field "live" Decode.int


fetchLivePlayers : String -> Cmd Msg
fetchLivePlayers apiUrl =
    Http.request
        { method = "GET"
        , headers = [ Http.header "accept" "application/json" ]
        , url = apiUrl
        , body = Http.emptyBody
        , expect = Http.expectJson GotPresence decodeLivePlayers
        , timeout = Just 10000
        , tracker = Nothing
        }


sendPresence : String -> String -> Bool -> Cmd Msg
sendPresence apiUrl sessionId playing =
    Http.request
        { method = "POST"
        , headers = [ Http.header "accept" "application/json" ]
        , url = apiUrl
        , body =
            Http.jsonBody
                (Encode.object
                    [ ( "id", Encode.string sessionId )
                    , ( "playing", Encode.bool playing )
                    ]
                )
        , expect = Http.expectJson GotPresence decodeLivePlayers
        , timeout = Just 10000
        , tracker = Nothing
        }
