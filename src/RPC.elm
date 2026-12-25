module RPC exposing (lamdera_handleEndpoints)

{-| What the outside may ask the server: one thing, whether it is awake.

With nobody connected for long, the server stops ticking: on 2026-12-26 the 3 o'clock tournament began at 3:04, when
its first visitor came. Nobody is told ten minutes before, and the bots sit down just as somebody arrives. The
notification relay (push/src/awake.ts) therefore calls POST /_r/awake before and during each tournament.

It answers the instant of the server's last tick, which tells how long it had slept. Nothing here is about anybody.

-}

import Effect.Time
import Json.Encode as E
import LamderaRPC exposing (HttpRequest, RPCResult(..), StatusCode(..))
import SeqDict
import Types exposing (BackendModel, BackendMsg)


lamdera_handleEndpoints : E.Value -> HttpRequest -> BackendModel -> ( RPCResult, BackendModel, Cmd BackendMsg )
lamdera_handleEndpoints _ request model =
    case request.endpoint of
        "awake" ->
            ( ResultJson
                (E.object
                    [ ( "tickedAt", E.int (Effect.Time.posixToMillis model.now) )
                    , ( "tournament", E.int model.tournament.number )
                    , ( "players", E.int (SeqDict.size model.tournament.rows) )
                    ]
                )
            , model
            , Cmd.none
            )

        _ ->
            ( LamderaRPC.failWith StatusNotFound "Unknown endpoint", model, Cmd.none )
