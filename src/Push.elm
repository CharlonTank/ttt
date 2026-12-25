module Push exposing (Note, answered, challengeNote, forgetVisit, inviteNote, register, relayReport, reminderNote, sendToSessions, tournamentNote, turnNote)

{-| Notifications on the phones of the iPhone and Android app. A device that
allowed them sends its token (RegisterPushToBackend): Apple's (APNs, hex) or
Google's (FCM). The backend posts each note to the relay (push/, a Cloudflare
Worker that signs for Apple and Google, which Lamdera can't), and forgets a
token the service calls dead.

The relay's shared secret is `Env.pushSecret`: empty in `lamdera live` (nothing
is sent), set in the dashboard's Config for production.

-}

import Duration
import Effect.Command as Command exposing (BackendOnly, Command)
import Effect.Http
import Effect.Lamdera exposing (SessionId)
import Env
import I18n exposing (Language(..))
import Json.Decode as D
import Json.Encode as E
import Rating
import SeqDict
import Types exposing (..)


type alias Cmd =
    Command BackendOnly ToFrontend BackendMsg


type alias Note =
    { kind : String
    , title : String
    , body : String
    , collapse : String
    , ttlS : Int
    , priority : Int
    }


relay : String
relay =
    "https://morpion-push.charlontank.workers.dev/send"


{-| A device's token, moved to this session if another one had it. -}
register : SessionId -> String -> Language -> BackendModel -> BackendModel
register sessionId token language model =
    case tokenService token of
        Just env ->
            { model
                | pushDevices =
                    model.pushDevices
                        |> SeqDict.filter (\other device -> other == sessionId || device.token /= token)
                        |> SeqDict.insert sessionId { token = token, env = env, language = language, addedAt = model.now }
            }

        Nothing ->
            model


{-| Which service takes the token, as the relay's "env": an iPhone's APNs token
is hex, an Android FCM token is longer and has a colon (`<instance id>:APA91b…`).
-}
tokenService : String -> Maybe String
tokenService token =
    let
        size =
            String.length token
    in
    if size >= 32 && size <= 200 && String.all Char.isHexDigit token then
        Just "prod"

    else if size >= 100 && size <= 4096 && String.contains ":" token && String.all fcmChar token then
        Just "fcm"

    else
        Nothing


fcmChar : Char -> Bool
fcmChar c =
    Char.isAlphaNum c || c == ':' || c == '_' || c == '-'


{-| The player came back: the reminders start over from this visit. -}
forgetVisit : PlayerKey -> BackendModel -> BackendModel
forgetVisit key model =
    { model | remindersSent = SeqDict.remove key model.remindersSent }


sendToSessions : List SessionId -> (Language -> Note) -> BackendModel -> Cmd
sendToSessions sessions note model =
    sessions
        |> List.filterMap (\sessionId -> SeqDict.get sessionId model.pushDevices |> Maybe.map (Tuple.pair sessionId))
        |> List.map (\( sessionId, device ) -> send sessionId device (note device.language))
        |> Command.batch


send : SessionId -> PushDevice -> Note -> Cmd
send sessionId device note =
    if String.isEmpty Env.pushSecret then
        Command.none

    else
        Effect.Http.request
            { method = "POST"
            , headers = [ Effect.Http.header "authorization" ("Bearer " ++ Env.pushSecret) ]
            , url = relay
            , body =
                Effect.Http.jsonBody
                    (E.object
                        [ ( "token", E.string device.token )
                        , ( "env", E.string device.env )
                        , ( "kind", E.string note.kind )
                        , ( "title", E.string note.title )
                        , ( "body", E.string note.body )
                        , ( "collapse", E.string note.collapse )
                        , ( "ttl_s", E.int note.ttlS )
                        , ( "priority", E.int note.priority )
                        ]
                    )
            , expect = Effect.Http.expectJson (Result.toMaybe >> PushAnswered sessionId device.token) (D.field "result" D.string)
            , timeout = Just (Duration.seconds 20)
            , tracker = Nothing
            }


{-| A player's report goes to the relay (POST /report), which keeps it until
the PC's sentinel takes it and tells the developer on Telegram.
-}
relayReport : Report -> Cmd
relayReport entry =
    if String.isEmpty Env.pushSecret then
        Command.none

    else
        Effect.Http.request
            { method = "POST"
            , headers = [ Effect.Http.header "authorization" ("Bearer " ++ Env.pushSecret) ]
            , url = String.replace "/send" "/report" relay
            , body =
                Effect.Http.jsonBody
                    (E.object
                        [ ( "name", E.string entry.name )
                        , ( "reason"
                          , E.string
                                (case entry.reason of
                                    OffensiveName ->
                                        "offensive name"

                                    Cheating ->
                                        "cheating"

                                    OtherReason ->
                                        "other"
                                )
                          )
                        , ( "from", E.string entry.fromName )
                        , ( "target"
                          , E.string
                                (case entry.target of
                                    AccountKey _ ->
                                        "account"

                                    GuestKey _ ->
                                        "guest"

                                    BotKey _ ->
                                        "bot"
                                )
                          )
                        ]
                    )
            , expect = Effect.Http.expectWhatever (\_ -> NoOpBackendMsg)
            , timeout = Just (Duration.seconds 20)
            , tracker = Nothing
            }


{-| "dead": the app was removed or the token replaced; Apple will never take it again. -}
answered : SessionId -> String -> Maybe String -> BackendModel -> BackendModel
answered sessionId token result model =
    case ( result, SeqDict.get sessionId model.pushDevices ) of
        ( Just "dead", Just device ) ->
            if device.token == token then
                { model | pushDevices = SeqDict.remove sessionId model.pushDevices }

            else
                model

        _ ->
            model



-- NOTES


{-| The opponent played while the player is away from the game (app closed or in the background). -}
turnNote : String -> String -> Language -> Note
turnNote gameKey opponent language =
    let
        ( title, body ) =
            case language of
                FR ->
                    ( "À toi de jouer !", opponent ++ " a joué, tu as 30 secondes." )

                EN ->
                    ( "Your move!", opponent ++ " played, you have 30 seconds." )
    in
    { kind = "turn", title = title, body = body, collapse = "turn-" ++ gameKey, ttlS = 30, priority = 10 }


{-| A friend opened the player's challenge link while the player was away: they wait. -}
challengeNote : String -> Language -> Note
challengeNote friend language =
    let
        ( title, body ) =
            case language of
                FR ->
                    ( "Défi accepté !", friend ++ " t'attend pour jouer, viens vite." )

                EN ->
                    ( "Challenge accepted!", friend ++ " is waiting for you, come and play." )
    in
    { kind = "challenge", title = title, body = body, collapse = "challenge", ttlS = 600, priority = 10 }


{-| Someone who follows the player invites them to a game while they are away. -}
inviteNote : String -> Language -> Note
inviteNote friend language =
    let
        ( title, body ) =
            case language of
                FR ->
                    ( friend ++ " te défie !", "Ouvre le jeu dans les 10 minutes pour jouer." )

                EN ->
                    ( friend ++ " challenges you!", "Open the game within 10 minutes to play." )
    in
    { kind = "invite", title = title, body = body, collapse = "invite", ttlS = 600, priority = 10 }


{-| The tournament the player signed up for starts in ten minutes. -}
tournamentNote : Language -> Note
tournamentNote language =
    let
        ( title, body ) =
            case language of
                FR ->
                    ( "Ton tournoi commence dans 10 minutes !", "Une heure, autant de parties que tu veux." )

                EN ->
                    ( "Your tournament starts in 10 minutes!", "One hour, as many games as you like." )
    in
    { kind = "tournament", title = title, body = body, collapse = "tournament", ttlS = 600, priority = 10 }


{-| The reminders after 3, 7 and 14 days away (step 1, 2, 3). -}
reminderNote : Int -> PlayerProfile -> Language -> Note
reminderNote step profile language =
    let
        t =
            I18n.translations language

        rating =
            String.fromInt (round profile.rating.value)

        provisional =
            Rating.isProvisional profile.rating

        toNextTier =
            Rating.nextTierAt profile.rating
                |> Maybe.map (\( tier, at ) -> ( I18n.tierName t tier, at - round profile.rating.value ))
                |> Maybe.andThen
                    (\( tier, points ) ->
                        if points > 0 && not provisional then
                            Just ( tier, points )

                        else
                            Nothing
                    )

        ( title, body ) =
            case ( step, language ) of
                ( 1, FR ) ->
                    ( "Une petite partie ?"
                    , if provisional then
                        "Quelques parties de plus et ton classement devient officiel."

                      else
                        "Ton classement : " ++ rating ++ ". Viens le défendre !"
                    )

                ( 1, EN ) ->
                    ( "Fancy a game?"
                    , if provisional then
                        "A few more games and your rating becomes official."

                      else
                        "Your rating: " ++ rating ++ ". Come and defend it!"
                    )

                ( 2, FR ) ->
                    ( "Ultimate Morpion"
                    , case toNextTier of
                        Just ( tier, points ) ->
                            "Plus que " ++ String.fromInt points ++ " points avant " ++ tier ++ ". Une partie ?"

                        Nothing ->
                            "Ça fait une semaine ! Une partie rapide ?"
                    )

                ( 2, EN ) ->
                    ( "Ultimate Morpion"
                    , case toNextTier of
                        Just ( tier, points ) ->
                            "Only " ++ String.fromInt points ++ " points to " ++ tier ++ ". Fancy a game?"

                        Nothing ->
                            "It's been a week! A quick game?"
                    )

                ( _, FR ) ->
                    ( "On t'attend !", "Deux semaines sans morpion ! Ton classement t'attend." )

                ( _, EN ) ->
                    ( "We miss you!", "Two weeks without a game! Your rating is waiting." )
    in
    { kind = "reminder", title = title, body = body, collapse = "reminder", ttlS = 6 * 3600, priority = 5 }
