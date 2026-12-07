port module Ports exposing
    ( pinballLivePlayers
    , pinballPasskeyResult
    , pinballTargetsScanned
    , pinballTurnstileToken
    , sendBlurCmd
    , sendCopyCmd
    , sendFocusCmd
    , sendIntent
    , sendOpenUrlCmd
    , sendPinballAudioStateCmd
    , sendPinballClearSaveCmd
    , sendPinballDomStateCmd
    , sendPinballNudgeCookieCmd
    , sendPinballPasskeyLoginCmd
    , sendPinballPasskeyLogoutCmd
    , sendPinballPasskeyRegisterCmd
    , sendPinballPresenceStreamCmd
    , sendPinballSaveGameCmd
    , sendPinballScanCmd
    , sendPinballSoundCmd
    , sendPinballStorageCmd
    , sendPinballTurnstileRequestCmd
    , sendPinballWinkMascotCmd
    , sendScrollBottomCmd
    , sendScrollTopCmd
    , shortcutPressed
    , typeChar
    )

import Json.Decode as Decode
import Json.Encode as Encode


port sendIntent : Encode.Value -> Cmd msg


port shortcutPressed : (String -> msg) -> Sub msg


port typeChar : (String -> msg) -> Sub msg


port pinballTargetsScanned : (Decode.Value -> msg) -> Sub msg


port pinballTurnstileToken : (Decode.Value -> msg) -> Sub msg


port pinballLivePlayers : (Int -> msg) -> Sub msg


port pinballPasskeyResult : (Decode.Value -> msg) -> Sub msg



-- PORTS HELPERS


sendCopyCmd : String -> String -> Cmd msg
sendCopyCmd key textVal =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "copy" )
            , ( "key", Encode.string key )
            , ( "text", Encode.string textVal )
            ]
        )


sendOpenUrlCmd : String -> Cmd msg
sendOpenUrlCmd url =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "openUrl" )
            , ( "url", Encode.string url )
            ]
        )


sendFocusCmd : Bool -> Cmd msg
sendFocusCmd scroll =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "focusInput" )
            , ( "scroll", Encode.bool scroll )
            ]
        )


sendBlurCmd : Cmd msg
sendBlurCmd =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "blurInput" ) ]
        )


sendScrollBottomCmd : Cmd msg
sendScrollBottomCmd =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "scrollBottom" ) ]
        )


sendScrollTopCmd : Cmd msg
sendScrollTopCmd =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "scrollTop" ) ]
        )


sendPinballScanCmd : { tableLeft : Float, tableRight : Float, tableTop : Float, tableBottom : Float, maxY : Float } -> Cmd msg
sendPinballScanCmd bounds =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "pinballScan" )
            , ( "tableLeft", Encode.float bounds.tableLeft )
            , ( "tableRight", Encode.float bounds.tableRight )
            , ( "tableTop", Encode.float bounds.tableTop )
            , ( "tableBottom", Encode.float bounds.tableBottom )
            , ( "maxY", Encode.float bounds.maxY )
            ]
        )


sendPinballStorageCmd : String -> String -> Cmd msg
sendPinballStorageCmd key val =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "pinballStorage" )
            , ( "key", Encode.string key )
            , ( "value", Encode.string val )
            ]
        )


sendPinballNudgeCookieCmd : Cmd msg
sendPinballNudgeCookieCmd =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "pinballNudgeCookie" ) ]
        )


sendPinballDomStateCmd : Bool -> Bool -> Cmd msg
sendPinballDomStateCmd active playing =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "pinballDomState" )
            , ( "active", Encode.bool active )
            , ( "playing", Encode.bool playing )
            ]
        )


sendPinballWinkMascotCmd : Cmd msg
sendPinballWinkMascotCmd =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "pinballWinkMascot" ) ]
        )


sendPinballSoundCmd : String -> Int -> Cmd msg
sendPinballSoundCmd sfx combo =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "pinballSound" )
            , ( "sfx", Encode.string sfx )
            , ( "combo", Encode.int combo )
            ]
        )


sendPinballAudioStateCmd : Bool -> Bool -> Cmd msg
sendPinballAudioStateCmd enabled playing =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "pinballAudioState" )
            , ( "enabled", Encode.bool enabled )
            , ( "playing", Encode.bool playing )
            ]
        )


sendPinballSaveGameCmd : Encode.Value -> Cmd msg
sendPinballSaveGameCmd data =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "pinballSaveGame" )
            , ( "data", data )
            ]
        )


sendPinballClearSaveCmd : Cmd msg
sendPinballClearSaveCmd =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "pinballClearSave" ) ]
        )


sendPinballTurnstileRequestCmd : String -> Cmd msg
sendPinballTurnstileRequestCmd siteKey =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "pinballTurnstileRequest" )
            , ( "siteKey", Encode.string siteKey )
            ]
        )


sendPinballPresenceStreamCmd : String -> String -> String -> Cmd msg
sendPinballPresenceStreamCmd streamUrl presenceUrl sessionId =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "pinballPresenceStream" )
            , ( "streamUrl", Encode.string streamUrl )
            , ( "presenceUrl", Encode.string presenceUrl )
            , ( "sessionId", Encode.string sessionId )
            ]
        )


sendPinballPasskeyRegisterCmd : String -> Cmd msg
sendPinballPasskeyRegisterCmd name =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "pinballPasskeyRegister" )
            , ( "name", Encode.string name )
            ]
        )


sendPinballPasskeyLoginCmd : Cmd msg
sendPinballPasskeyLoginCmd =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "pinballPasskeyLogin" ) ]
        )


sendPinballPasskeyLogoutCmd : Cmd msg
sendPinballPasskeyLogoutCmd =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "pinballPasskeyLogout" ) ]
        )
