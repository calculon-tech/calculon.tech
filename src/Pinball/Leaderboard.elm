module Pinball.Leaderboard exposing
    ( fetchLeaderboardCmd
    , handleGotLeaderboard
    , handleGotSubmitScore
    , scoresApiUrl
    , submitScore
    )

import Http
import Json.Decode as Decode
import Json.Encode as Encode
import Pinball.Types
    exposing
        ( LeaderboardPayload
        , Model
        , Msg(..)
        , decodeLeaderboardPayload
        , highScoreKey
        , usernameKey
        )
import Ports exposing (sendPinballStorageCmd)
import Url


scoresApiUrl : String -> String
scoresApiUrl siteOrigin =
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
        "https://calculon.tech/home/api/scores"

    else
        "/home/api/scores"


fetchLeaderboardCmd : String -> String -> Cmd Msg
fetchLeaderboardCmd apiUrl username =
    let
        url =
            if String.isEmpty username then
                apiUrl

            else
                apiUrl ++ "?name=" ++ Url.percentEncode username
    in
    Http.request
        { method = "GET"
        , headers = [ Http.header "accept" "application/json" ]
        , url = url
        , body = Http.emptyBody
        , expect = Http.expectJson GotLeaderboard decodeLeaderboardPayload
        , timeout = Just 10000
        , tracker = Nothing
        }


isValidUsernameChar : Char -> Bool
isValidUsernameChar c =
    Char.isAlphaNum c || c == ' ' || c == '_' || c == '.' || c == '-'


isValidUsername : String -> Bool
isValidUsername name =
    let
        len =
            String.length name
    in
    len >= 1 && len <= 12 && String.all isValidUsernameChar name


expectScoreResponse : Http.Expect Msg
expectScoreResponse =
    Http.expectStringResponse GotSubmitScore
        (\response ->
            case response of
                Http.BadUrl_ _ ->
                    Err "Could not reach leaderboard"

                Http.Timeout_ ->
                    Err "Could not reach leaderboard"

                Http.NetworkError_ ->
                    Err "Could not reach leaderboard"

                Http.BadStatus_ metadata body ->
                    case Decode.decodeString (Decode.field "error" Decode.string) body of
                        Ok errMsg ->
                            Err errMsg

                        Err _ ->
                            Err ("HTTP " ++ String.fromInt metadata.statusCode)

                Http.GoodStatus_ _ body ->
                    case Decode.decodeString decodeLeaderboardPayload body of
                        Ok payload ->
                            Ok payload

                        Err _ ->
                            Err "Invalid leaderboard response"
        )


submitScore : Bool -> Model -> ( Model, Cmd Msg )
submitScore fromUserAction model =
    let
        rawName =
            String.trim model.usernameInput

        best =
            max model.highScore model.score
    in
    if String.isEmpty rawName then
        if fromUserAction then
            ( { model | boardStatus = Just { text = "Enter a username (max 12 chars).", isErr = True } }
            , Cmd.none
            )

        else
            ( model, Cmd.none )

    else if not (isValidUsername rawName) then
        if fromUserAction then
            ( { model | boardStatus = Just { text = "Use 1–12 letters, numbers, or _ . -", isErr = True } }
            , Cmd.none
            )

        else
            ( model, Cmd.none )

    else if best < 1 then
        if fromUserAction then
            ( { model | boardStatus = Just { text = "Play a round to set a score first!", isErr = True } }
            , Cmd.none
            )

        else
            ( model, Cmd.none )

    else
        ( { model
            | username = rawName
            , usernameInput = rawName
            , submitting = True
            , boardStatus = Just { text = "Submitting...", isErr = False }
          }
        , Cmd.batch
            [ sendPinballStorageCmd usernameKey rawName
            , Http.request
                { method = "POST"
                , headers = []
                , url = model.scoresUrl
                , body =
                    Http.jsonBody
                        (Encode.object
                            [ ( "name", Encode.string rawName )
                            , ( "score", Encode.int best )
                            ]
                        )
                , expect = expectScoreResponse
                , timeout = Just 10000
                , tracker = Nothing
                }
            ]
        )


handleGotLeaderboard : Result Http.Error LeaderboardPayload -> Model -> ( Model, Cmd Msg )
handleGotLeaderboard result model =
    case result of
        Ok payload ->
            let
                ( nextHigh, saveCmd ) =
                    case payload.you of
                        Just youRow ->
                            if youRow.score > model.highScore then
                                ( youRow.score
                                , sendPinballStorageCmd highScoreKey (String.fromInt youRow.score)
                                )

                            else
                                ( model.highScore, Cmd.none )

                        Nothing ->
                            ( model.highScore, Cmd.none )
            in
            ( { model
                | boardLoaded = True
                , globalBoard = payload.top
                , globalTotal = payload.total
                , globalYou = payload.you
                , highScore = nextHigh
              }
            , saveCmd
            )

        Err _ ->
            ( { model
                | boardLoaded = True
                , globalBoard = []
              }
            , Cmd.none
            )


handleGotSubmitScore : Result String LeaderboardPayload -> Model -> ( Model, Cmd Msg )
handleGotSubmitScore result model =
    case result of
        Ok payload ->
            let
                nextBoard =
                    if List.isEmpty payload.top then
                        model.globalBoard

                    else
                        payload.top

                nextYou =
                    case payload.you of
                        Just y ->
                            Just y

                        Nothing ->
                            model.globalYou

                rankText =
                    case nextYou of
                        Just y ->
                            "Ranked #" ++ String.fromInt y.rank

                        Nothing ->
                            "Saved!"
            in
            ( { model
                | submitting = False
                , boardLoaded = True
                , globalBoard = nextBoard
                , globalTotal = payload.total
                , globalYou = nextYou
                , boardStatus = Just { text = rankText ++ " on leaderboard", isErr = False }
              }
            , Cmd.none
            )

        Err errMsg ->
            ( { model
                | submitting = False
                , boardStatus =
                    Just
                        { text =
                            if String.isEmpty errMsg then
                                "Could not reach leaderboard"

                            else
                                errMsg
                        , isErr = True
                        }
              }
            , Cmd.none
            )
