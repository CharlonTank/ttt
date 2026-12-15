module Feedback exposing (adminView, receive, shot, shotFetched, trust)

{-| Shake the phone to say what's wrong, as in Tamalou (Charles, 15/12/2026):
the app takes a picture of the screen at the shake (elm-pkg-js/native.js),
the player writes a few words, and it comes here.

The server keeps the words (the last `keep`), and sends everything, picture
included, to the relay (push/, POST /feedback), which keeps it for the PC:
scripts/retours.py takes it every minute. A feedback from an admin or a
trusted player wakes the developer's Claude session (session "morpion") at
once; the others reach Charles on Telegram only. Who is trusted is decided
here, from the account, never from what the app says.

The admins (Admins) see the feedbacks and manage the trusted list on /admin.

-}

import Admins
import Duration
import Effect.Command as Command exposing (BackendOnly, Command)
import Effect.Http
import Effect.Lamdera exposing (ClientId, SessionId)
import Effect.Time
import Env
import Json.Encode as E
import Ladder
import List.Extra
import SeqDict
import Types exposing (..)


type alias Cmd =
    Command BackendOnly ToFrontend BackendMsg


keep : Int
keep =
    300


{-| At most this many from one player in an hour. -}
perHour : Int
perHour =
    6


relay : String
relay =
    "https://morpion-push.charlontank.workers.dev"


receive : SessionId -> ClientId -> { text : String, context : String, shot : String } -> BackendModel -> ( BackendModel, Cmd )
receive sessionId clientId given model =
    let
        key =
            Ladder.keyOf sessionId model

        text =
            String.left 2000 (String.trim given.text)

        picture =
            if String.startsWith "data:image/jpeg;base64," given.shot && String.length given.shot <= 700000 then
                given.shot

            else
                ""

        recent =
            model.feedbacks
                |> List.filter
                    (\f ->
                        f.from == key && Effect.Time.posixToMillis model.now - Effect.Time.posixToMillis f.at < 3600000
                    )
                |> List.length

        trusted =
            case key of
                AccountKey accountId ->
                    Admins.isAdminAccount accountId model || List.member accountId model.trusted

                _ ->
                    False

        feedback =
            { id = model.nextFeedbackId
            , from = key
            , name = (Ladder.myProfile sessionId model).name
            , text = text
            , context = String.left 4000 given.context
            , trusted = trusted
            , hasShot = picture /= ""
            , at = model.now
            }

        thanks =
            Effect.Lamdera.sendToFrontend clientId FeedbackSentToFrontend
    in
    if (text == "" && picture == "") || recent >= perHour then
        -- nothing to say, or too many: thanked all the same, nothing kept
        ( model, thanks )

    else
        ( { model
            | feedbacks = List.take keep (feedback :: model.feedbacks)
            , nextFeedbackId = model.nextFeedbackId + 1
          }
        , Command.batch [ thanks, send feedback (case key of
                AccountKey _ ->
                    True

                _ ->
                    False
            ) picture ]
        )


send : Feedback -> Bool -> String -> Cmd
send feedback signedIn picture =
    if String.isEmpty Env.pushSecret then
        Command.none

    else
        Effect.Http.request
            { method = "POST"
            , headers = [ Effect.Http.header "authorization" ("Bearer " ++ Env.pushSecret) ]
            , url = relay ++ "/feedback"
            , body =
                Effect.Http.jsonBody
                    (E.object
                        [ ( "id", E.int feedback.id )
                        , ( "name", E.string feedback.name )
                        , ( "signedIn", E.bool signedIn )
                        , ( "trusted", E.bool feedback.trusted )
                        , ( "text", E.string feedback.text )
                        , ( "context", E.string feedback.context )
                        , ( "shot", E.string picture )
                        , ( "at", E.int (Effect.Time.posixToMillis feedback.at) )
                        ]
                    )
            , expect = Effect.Http.expectWhatever (\_ -> NoOpBackendMsg)
            , timeout = Just (Duration.seconds 30)
            , tracker = Nothing
            }



-- ADMIN


adminView : SessionId -> ClientId -> String -> BackendModel -> ( BackendModel, Cmd )
adminView sessionId clientId notice model =
    if Admins.isAdmin sessionId model then
        ( model
        , Effect.Lamdera.sendToFrontend clientId
            (AdminViewToFrontend
                { accounts = SeqDict.size model.accounts
                , guests = SeqDict.size model.guests
                , connected = SeqDict.size model.connections
                , liveGames = SeqDict.size model.games
                , feedbacks = List.map row model.feedbacks
                , trusted =
                    model.trusted
                        |> List.filterMap
                            (\id ->
                                SeqDict.get id model.accounts
                                    |> Maybe.map (\account -> { id = id, name = account.profile.name })
                            )
                , notice = notice
                }
            )
        )

    else
        ( model, Command.none )


row : Feedback -> FeedbackRow
row f =
    { id = f.id
    , name = f.name
    , signedIn =
        case f.from of
            AccountKey _ ->
                True

            _ ->
                False
    , text = f.text
    , context = f.context
    , trusted = f.trusted
    , hasShot = f.hasShot
    , at = f.at
    }


{-| Add a trusted player by pseudo (any case), or remove one by account id. -}
trust : SessionId -> ClientId -> String -> Bool -> BackendModel -> ( BackendModel, Cmd )
trust sessionId clientId who on model =
    if not (Admins.isAdmin sessionId model) then
        ( model, Command.none )

    else if on then
        case
            SeqDict.toList model.accounts
                |> List.Extra.find (\( _, account ) -> String.toLower account.profile.name == String.toLower (String.trim who))
        of
            Just ( accountId, account ) ->
                adminView sessionId
                    clientId
                    (account.profile.name ++ " ✓")
                    { model | trusted = accountId :: List.filter ((/=) accountId) model.trusted }

            Nothing ->
                adminView sessionId clientId ("? " ++ who) model

    else
        adminView sessionId clientId "" { model | trusted = List.filter ((/=) who) model.trusted }


{-| A feedback's picture, kept by the relay for 90 days. -}
shot : SessionId -> ClientId -> Int -> BackendModel -> ( BackendModel, Cmd )
shot sessionId clientId id model =
    if Admins.isAdmin sessionId model && not (String.isEmpty Env.pushSecret) then
        ( model
        , Effect.Http.request
            { method = "POST"
            , headers = [ Effect.Http.header "authorization" ("Bearer " ++ Env.pushSecret) ]
            , url = relay ++ "/feedback/shot"
            , body = Effect.Http.jsonBody (E.object [ ( "id", E.int id ) ])
            , expect = Effect.Http.expectString (FeedbackShotFetched clientId id)
            , timeout = Just (Duration.seconds 30)
            , tracker = Nothing
            }
        )

    else
        ( model, Command.none )


shotFetched : ClientId -> Int -> Result Effect.Http.Error String -> BackendModel -> ( BackendModel, Cmd )
shotFetched clientId id result model =
    ( model
    , Effect.Lamdera.sendToFrontend clientId
        (AdminShotToFrontend id
            (case result of
                Ok picture ->
                    if String.startsWith "data:image/" picture then
                        picture

                    else
                        ""

                Err _ ->
                    ""
            )
        )
    )
