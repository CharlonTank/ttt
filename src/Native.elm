port module Native exposing (appleSignIn, askPermission, haptic, notNow, requestDiag, requestStatus, share, subscription)

{-| The iPhone and Android app (Capacitor, capacitor/) loads this site in a web
view and adds `window.Capacitor`. elm-pkg-js/native.js talks to its plugins:
notifications (permission, APNs token, a tapped notification) and haptics, the
installed app's version, the phone being shaken (with a picture of the
screen, for the feedback window), and Sign in with Apple (the iPhone app's own
plugin, capacitor/ios/App/App/AppDelegate.swift). In a plain browser it answers NativeWeb and
ignores everything else.
-}

import Effect.Command as Command exposing (Command, FrontendOnly)
import Effect.Subscription as Subscription exposing (Subscription)
import Json.Decode as D
import Json.Encode as E
import Lamdera.Json as Json
import Types exposing (AppleOp(..), NativeApp, NativeEvent(..), NativeInfo, PushPermission(..))


port nativeOut_ : E.Value -> Cmd msg


port nativeIn_ : (Json.Value -> msg) -> Sub msg


out : String -> List ( String, E.Value ) -> Command FrontendOnly toMsg msg
out kind fields =
    Command.sendToJs "nativeOut_" nativeOut_ (E.object (( "kind", E.string kind ) :: fields))


{-| Answered by NativeWeb, or NativeStatus (then NativePushToken when allowed). -}
requestStatus : Command FrontendOnly toMsg msg
requestStatus =
    out "status" []


{-| iOS's own question; answered by NativeStatus (and a token if allowed). -}
askPermission : Command FrontendOnly toMsg msg
askPermission =
    out "ask" []


{-| "Not now" to our question: counted on the device, asked again 14 days later at most 3 times. -}
notNow : Command FrontendOnly toMsg msg
notNow =
    out "notNow" []


{-| The phone's motion as the shake detection sees it, for the feedback's
context; answered by NativeDiag (not at all in a browser).
-}
requestDiag : Command FrontendOnly toMsg msg
requestDiag =
    out "diag" []


{-| "LIGHT", "MEDIUM" or "HEAVY". -}
haptic : String -> Command FrontendOnly toMsg msg
haptic style =
    out "haptic" [ ( "style", E.string style ) ]


{-| The share sheet (the app's, or the browser's); without one the link is
copied, answered by NativeCopied.
-}
share : { title : String, text : String, url : String } -> Command FrontendOnly toMsg msg
share { title, text, url } =
    out "share" [ ( "title", E.string title ), ( "text", E.string text ), ( "url", E.string url ) ]


{-| Apple's sheet (Face ID or the Apple ID password); answered by NativeApple
with the identity token, or NativeAppleFailed ("canceled" when closed).
-}
appleSignIn : AppleOp -> Command FrontendOnly toMsg msg
appleSignIn op =
    out "appleSignIn" [ ( "op", E.string (appleOpToString op) ) ]


appleOpToString : AppleOp -> String
appleOpToString op =
    case op of
        AppleIn ->
            "in"

        AppleDelete ->
            "delete"


appleOpDecoder : D.Decoder AppleOp
appleOpDecoder =
    D.oneOf [ D.field "op" D.string, D.succeed "in" ]
        |> D.map
            (\op ->
                if op == "delete" then
                    AppleDelete

                else
                    AppleIn
            )


subscription : (NativeEvent -> msg) -> Subscription FrontendOnly msg
subscription toMsg =
    Subscription.fromJs "nativeIn_"
        nativeIn_
        (Json.decodeValue decoder >> Result.withDefault NativeUnknown >> toMsg)


decoder : D.Decoder NativeEvent
decoder =
    D.field "kind" D.string
        |> D.andThen
            (\kind ->
                case kind of
                    "web" ->
                        D.succeed NativeWeb

                    "native" ->
                        D.map6 NativeInfo
                            (D.field "platform" D.string)
                            (D.field "push" (D.map permission D.string))
                            (D.field "notNow" D.int)
                            (D.field "askedAt" D.int)
                            (D.oneOf [ D.field "app" appDecoder, D.succeed { version = "", build = 0, channel = "store" } ])
                            (D.oneOf [ D.field "apple" D.bool, D.succeed False ])
                            |> D.map NativeStatus

                    "apple" ->
                        D.map2 NativeApple appleOpDecoder (D.field "token" D.string)

                    "appleFailed" ->
                        D.map2 NativeAppleFailed appleOpDecoder (D.oneOf [ D.field "error" D.string, D.succeed "" ])

                    "shake" ->
                        D.map NativeShake (D.oneOf [ D.field "shot" D.string, D.succeed "" ])

                    "diag" ->
                        D.map NativeDiag (D.oneOf [ D.field "text" D.string, D.succeed "" ])

                    "pushToken" ->
                        D.map NativePushToken (D.field "token" D.string)

                    "copied" ->
                        D.succeed NativeCopied

                    "pushOpened" ->
                        D.map NativePushOpened (D.oneOf [ D.field "what" D.string, D.succeed "" ])

                    _ ->
                        D.succeed NativeUnknown
            )


appDecoder : D.Decoder NativeApp
appDecoder =
    D.map3 NativeApp
        (D.oneOf [ D.field "version" D.string, D.succeed "" ])
        (D.oneOf [ D.field "build" D.int, D.succeed 0 ])
        (D.oneOf [ D.field "channel" D.string, D.succeed "store" ])


permission : String -> PushPermission
permission value =
    case value of
        "granted" ->
            PushGranted

        "denied" ->
            PushDenied

        _ ->
            PushPrompt
