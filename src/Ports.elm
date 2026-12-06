port module Ports exposing
    ( sendBlurCmd
    , sendCopyCmd
    , sendFocusCmd
    , sendIntent
    , sendOpenUrlCmd
    , sendScrollBottomCmd
    , sendScrollTopCmd
    , sendStartPinballCmd
    , shortcutPressed
    , typeChar
    )

import Json.Encode as Encode
import Types exposing (Msg)


port sendIntent : Encode.Value -> Cmd msg


port shortcutPressed : (String -> msg) -> Sub msg


port typeChar : (String -> msg) -> Sub msg



-- PORTS HELPERS


sendCopyCmd : String -> String -> Cmd Msg
sendCopyCmd key textVal =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "copy" )
            , ( "key", Encode.string key )
            , ( "text", Encode.string textVal )
            ]
        )


sendOpenUrlCmd : String -> Cmd Msg
sendOpenUrlCmd url =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "openUrl" )
            , ( "url", Encode.string url )
            ]
        )


sendFocusCmd : Bool -> Cmd Msg
sendFocusCmd scroll =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "focusInput" )
            , ( "scroll", Encode.bool scroll )
            ]
        )


sendBlurCmd : Cmd Msg
sendBlurCmd =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "blurInput" ) ]
        )


sendScrollBottomCmd : Cmd Msg
sendScrollBottomCmd =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "scrollBottom" ) ]
        )


sendScrollTopCmd : Cmd Msg
sendScrollTopCmd =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "scrollTop" ) ]
        )


sendStartPinballCmd : Cmd Msg
sendStartPinballCmd =
    sendIntent
        (Encode.object
            [ ( "kind", Encode.string "startPinball" ) ]
        )
