module Pinball.Leaderboard exposing
    ( fetchLeaderboardCmd
    , handleGotLeaderboard
    , handleGotPasskeyResult
    , handleGotSubmitScore
    , handleGotTurnstileToken
    , scoresApiUrl
    , startPasskeyLogin
    , startPasskeyLogout
    , startPasskeyRegister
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
        , submitOptKey
        , usernameKey
        )
import Ports
    exposing
        ( sendPinballNudgeCookieCmd
        , sendPinballPasskeyLoginCmd
        , sendPinballPasskeyLogoutCmd
        , sendPinballPasskeyRegisterCmd
        , sendPinballStorageCmd
        , sendPinballTurnstileRequestCmd
        )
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


postScoreCmd : String -> String -> Int -> Maybe String -> Cmd Msg
postScoreCmd scoresUrl name score maybeToken =
    let
        baseFields =
            [ ( "name", Encode.string name )
            , ( "score", Encode.int score )
            ]

        fields =
            case maybeToken of
                Just token ->
                    baseFields ++ [ ( "turnstileToken", Encode.string token ) ]

                Nothing ->
                    baseFields
    in
    Http.request
        { method = "POST"
        , headers = []
        , url = scoresUrl
        , body = Http.jsonBody (Encode.object fields)
        , expect = expectScoreResponse
        , timeout = Just 10000
        , tracker = Nothing
        }


submitScore : Bool -> Model -> ( Model, Cmd Msg )
submitScore fromUserAction model =
    let
        rawName =
            String.trim model.usernameInput

        best =
            max model.highScore model.score
    in
    if model.submitting then
        ( model, Cmd.none )

    else if String.isEmpty rawName then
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
        let
            isPasskeyMatch =
                case model.passkeyUser of
                    Just authName ->
                        String.toLower (String.trim authName) == String.toLower rawName

                    Nothing ->
                        False

            nudgeDismissCmd =
                if model.showNudge then
                    Cmd.batch
                        [ sendPinballNudgeCookieCmd
                        , sendPinballStorageCmd submitOptKey "true"
                        ]

                else
                    Cmd.none

            nextOptIn =
                model.submitOptIn || model.showNudge

            directSubmit =
                ( { model
                    | username = rawName
                    , usernameInput = rawName
                    , editingUsername = False
                    , submitOptIn = nextOptIn
                    , nudged = model.nudged || model.showNudge
                    , showNudge = False
                    , submitting = True
                    , pendingScoreSubmit = Nothing
                    , boardStatus = Just { text = "Submitting...", isErr = False }
                  }
                , Cmd.batch
                    [ sendPinballStorageCmd usernameKey rawName
                    , nudgeDismissCmd
                    , postScoreCmd model.scoresUrl rawName best Nothing
                    ]
                )
        in
        if isPasskeyMatch then
            directSubmit

        else
            case Maybe.map String.trim model.turnstileSiteKey of
                Just siteKey ->
                    if String.isEmpty siteKey then
                        directSubmit

                    else
                        ( { model
                            | username = rawName
                            , usernameInput = rawName
                            , editingUsername = False
                            , submitOptIn = nextOptIn
                            , nudged = model.nudged || model.showNudge
                            , showNudge = False
                            , submitting = True
                            , pendingScoreSubmit = Just { name = rawName, score = best }
                            , boardStatus = Just { text = "Verifying...", isErr = False }
                          }
                        , Cmd.batch
                            [ sendPinballStorageCmd usernameKey rawName
                            , nudgeDismissCmd
                            , sendPinballTurnstileRequestCmd siteKey
                            ]
                        )

                Nothing ->
                    directSubmit


type alias TurnstileResult =
    { ok : Bool
    , token : Maybe String
    , error : Maybe String
    }


decodeTurnstileResult : Decode.Decoder TurnstileResult
decodeTurnstileResult =
    Decode.map3 TurnstileResult
        (Decode.field "ok" Decode.bool)
        (Decode.oneOf [ Decode.field "token" (Decode.nullable Decode.string), Decode.succeed Nothing ])
        (Decode.oneOf [ Decode.field "error" (Decode.nullable Decode.string), Decode.succeed Nothing ])


handleGotTurnstileToken : Decode.Value -> Model -> ( Model, Cmd Msg )
handleGotTurnstileToken val model =
    let
        defaultErr =
            "Verification failed — try again"
    in
    case model.pendingScoreSubmit of
        Nothing ->
            ( model, Cmd.none )

        Just pending ->
            case Decode.decodeValue decodeTurnstileResult val of
                Ok res ->
                    case ( res.ok, res.token ) of
                        ( True, Just token ) ->
                            if String.isEmpty (String.trim token) then
                                ( { model
                                    | submitting = False
                                    , pendingScoreSubmit = Nothing
                                    , boardStatus = Just { text = defaultErr, isErr = True }
                                  }
                                , Cmd.none
                                )

                            else
                                ( { model
                                    | pendingScoreSubmit = Nothing
                                    , boardStatus = Just { text = "Submitting...", isErr = False }
                                  }
                                , postScoreCmd model.scoresUrl pending.name pending.score (Just token)
                                )

                        _ ->
                            let
                                errMsg =
                                    case res.error of
                                        Just msg ->
                                            if String.isEmpty (String.trim msg) then
                                                defaultErr

                                            else
                                                msg

                                        Nothing ->
                                            defaultErr
                            in
                            ( { model
                                | submitting = False
                                , pendingScoreSubmit = Nothing
                                , boardStatus = Just { text = errMsg, isErr = True }
                              }
                            , Cmd.none
                            )

                Err _ ->
                    ( { model
                        | submitting = False
                        , pendingScoreSubmit = Nothing
                        , boardStatus = Just { text = defaultErr, isErr = True }
                      }
                    , Cmd.none
                    )


handleGotLeaderboard : Result Http.Error LeaderboardPayload -> Model -> ( Model, Cmd Msg )
handleGotLeaderboard result model =
    case result of
        Ok payload ->
            let
                ( nextHigh, saveHighCmd ) =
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

                authState =
                    case Maybe.map (String.left 12 << String.trim) payload.authenticatedUser of
                        Just authName ->
                            if String.isEmpty authName then
                                { passkeyUser = Nothing
                                , username = model.username
                                , usernameInput = model.usernameInput
                                , editingUsername = model.editingUsername
                                , saveUserCmd = Cmd.none
                                }

                            else
                                { passkeyUser = Just authName
                                , username = authName
                                , usernameInput = authName
                                , editingUsername = False
                                , saveUserCmd = sendPinballStorageCmd usernameKey authName
                                }

                        Nothing ->
                            { passkeyUser = Nothing
                            , username = model.username
                            , usernameInput = model.usernameInput
                            , editingUsername = model.editingUsername
                            , saveUserCmd = Cmd.none
                            }
            in
            ( { model
                | boardLoaded = True
                , globalBoard = payload.top
                , globalTotal = payload.total
                , globalYou = payload.you
                , highScore = nextHigh
                , turnstileSiteKey = payload.turnstileSiteKey
                , passkeyUser = authState.passkeyUser
                , username = authState.username
                , usernameInput = authState.usernameInput
                , editingUsername = authState.editingUsername
              }
            , Cmd.batch [ saveHighCmd, authState.saveUserCmd ]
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

                nextTurnstileSiteKey =
                    case payload.turnstileSiteKey of
                        Just _ ->
                            payload.turnstileSiteKey

                        Nothing ->
                            model.turnstileSiteKey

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
                , turnstileSiteKey = nextTurnstileSiteKey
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


startPasskeyRegister : Model -> ( Model, Cmd Msg )
startPasskeyRegister model =
    let
        candidate =
            if model.editingUsername || String.isEmpty (String.trim model.username) then
                String.trim model.usernameInput

            else
                String.trim model.username
    in
    if model.passkeyBusy || not model.passkeySupported then
        ( model, Cmd.none )

    else if String.isEmpty candidate then
        ( { model | boardStatus = Just { text = "Enter a username (max 12 chars).", isErr = True } }
        , Cmd.none
        )

    else if not (isValidUsername candidate) then
        ( { model | boardStatus = Just { text = "Use 1–12 letters, numbers, or _ . -", isErr = True } }
        , Cmd.none
        )

    else
        ( { model
            | passkeyBusy = True
            , boardStatus = Just { text = "Creating passkey...", isErr = False }
          }
        , sendPinballPasskeyRegisterCmd candidate
        )


startPasskeyLogin : Model -> ( Model, Cmd Msg )
startPasskeyLogin model =
    if model.passkeyBusy || not model.passkeySupported then
        ( model, Cmd.none )

    else
        ( { model
            | passkeyBusy = True
            , boardStatus = Just { text = "Waiting for passkey...", isErr = False }
          }
        , sendPinballPasskeyLoginCmd
        )


startPasskeyLogout : Model -> ( Model, Cmd Msg )
startPasskeyLogout model =
    if model.passkeyBusy then
        ( model, Cmd.none )

    else
        ( { model
            | passkeyBusy = True
            , boardStatus = Just { text = "Signing out...", isErr = False }
          }
        , sendPinballPasskeyLogoutCmd
        )


type alias PasskeyResult =
    { ok : Bool
    , action : String
    , name : Maybe String
    , error : Maybe String
    }


decodePasskeyResult : Decode.Decoder PasskeyResult
decodePasskeyResult =
    Decode.map4 PasskeyResult
        (Decode.field "ok" Decode.bool)
        (Decode.oneOf [ Decode.field "action" Decode.string, Decode.succeed "" ])
        (Decode.oneOf [ Decode.field "name" (Decode.nullable Decode.string), Decode.succeed Nothing ])
        (Decode.oneOf [ Decode.field "error" (Decode.nullable Decode.string), Decode.succeed Nothing ])


handleGotPasskeyResult : Decode.Value -> Model -> ( Model, Cmd Msg )
handleGotPasskeyResult val model =
    case Decode.decodeValue decodePasskeyResult val of
        Ok res ->
            if res.ok then
                if res.action == "logout" then
                    ( { model
                        | passkeyUser = Nothing
                        , passkeyBusy = False
                        , boardStatus = Just { text = "Signed out", isErr = False }
                      }
                    , Cmd.none
                    )

                else
                    case Maybe.map (String.left 12 << String.trim) res.name of
                        Just name ->
                            if String.isEmpty name then
                                ( { model
                                    | passkeyBusy = False
                                    , boardStatus = Just { text = "Passkey sign-in failed", isErr = True }
                                  }
                                , Cmd.none
                                )

                            else
                                let
                                    statusText =
                                        if res.action == "register" then
                                            "Passkey claimed for " ++ name

                                        else
                                            "Signed in as " ++ name
                                in
                                ( { model
                                    | passkeyUser = Just name
                                    , username = name
                                    , usernameInput = name
                                    , editingUsername = False
                                    , passkeyBusy = False
                                    , boardStatus = Just { text = statusText, isErr = False }
                                  }
                                , Cmd.batch
                                    [ sendPinballStorageCmd usernameKey name
                                    , fetchLeaderboardCmd model.scoresUrl name
                                    ]
                                )

                        Nothing ->
                            ( { model
                                | passkeyBusy = False
                                , boardStatus = Just { text = "Passkey sign-in failed", isErr = True }
                              }
                            , Cmd.none
                            )

            else
                let
                    errMsg =
                        case res.error of
                            Just msg ->
                                if String.isEmpty (String.trim msg) then
                                    "Passkey action failed"

                                else
                                    msg

                            Nothing ->
                                "Passkey action failed"
                in
                ( { model
                    | passkeyBusy = False
                    , boardStatus = Just { text = errMsg, isErr = True }
                  }
                , Cmd.none
                )

        Err _ ->
            ( { model
                | passkeyBusy = False
                , boardStatus = Just { text = "Passkey action failed", isErr = True }
              }
            , Cmd.none
            )
