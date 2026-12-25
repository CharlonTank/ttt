module Friends exposing (botAccepts, carry, decline, details, follow, forget, invite, list, pendingInvite, presence, search, sendList)

{-| Friends, as in Tamalou (its docs/SPEC.md 7.16, itself as on Lichess): one follows a player, nobody has to accept.
The list says who is online, and a player who is there can be invited to an unrated game.

Nothing here tells a bot from a person: a bot is followed and found like anybody, is online by hours of its own, and
answers an invitation after a few seconds when it is there, never when it is not, like someone away from their phone.
Players are named by their public reference only (Ladder.refOf).

-}

import Duration
import Effect.Command as Command exposing (BackendOnly, Command)
import Effect.Lamdera exposing (SessionId)
import Effect.Process
import Effect.Task
import Effect.Time
import History
import Ladder
import List.Extra
import Push
import Random
import SeqDict
import Types exposing (..)


type alias Cmd =
    Command BackendOnly ToFrontend BackendMsg


maxFollowed : Int
maxFollowed =
    300


followedBy : PlayerKey -> BackendModel -> List PlayerKey
followedBy key model =
    SeqDict.get key model.follows |> Maybe.withDefault []


exists : BackendModel -> PlayerKey -> Bool
exists model key =
    case key of
        GuestKey sessionId ->
            SeqDict.member sessionId model.guests

        AccountKey accountId ->
            SeqDict.member accountId model.accounts

        BotKey botId ->
            SeqDict.member botId model.bots


presence : PlayerKey -> BackendModel -> Presence
presence key model =
    if Ladder.inLiveGame key model then
        PresencePlaying

    else
        let
            here =
                case key of
                    BotKey botId ->
                        botIsHere botId model

                    _ ->
                        Ladder.isOnline key model
        in
        if here then
            PresenceOnline

        else
            PresenceAway


{-| A bot is there in stretches of 45 minutes of its own, one in seven, and for a few minutes after a game.
-}
botIsHere : String -> BackendModel -> Bool
botIsHere botId model =
    let
        now =
            Effect.Time.posixToMillis model.now

        hash seed =
            String.foldl (\char h -> modBy 1000003 (h * 31 + Char.toCode char)) seed botId

        stretch =
            45 * 60 * 1000

        lastSeen =
            Effect.Time.posixToMillis (Ladder.profileOf (BotKey botId) model).lastSeen
    in
    (modBy 7 (hash (modBy 1000003 ((now + hash 7 * 2700) // stretch))) == 0)
        || (now >= lastSeen && now - lastSeen < 4 * 60 * 1000)


row : PlayerKey -> BackendModel -> PlayerKey -> FriendRow
row me model key =
    let
        profile =
            Ladder.profileOf key model
    in
    { ref = Ladder.refOf key
    , name = profile.name
    , rating = profile.rating
    , presence = presence key model
    , followed = List.member key (followedBy me model)
    }


list : PlayerKey -> BackendModel -> FriendsList
list me model =
    let
        order r =
            ( case r.presence of
                PresenceOnline ->
                    0

                PresencePlaying ->
                    1

                PresenceAway ->
                    2
            , String.toLower r.name
            )

        rows keys =
            List.filter (exists model) keys |> List.map (row me model) |> List.sortBy order
    in
    { following = rows (followedBy me model)
    , followers =
        SeqDict.toList model.follows
            |> List.filterMap
                (\( key, followed ) ->
                    if List.member me followed then
                        Just key

                    else
                        Nothing
                )
            |> rows
    }


sendList : SessionId -> BackendModel -> Cmd
sendList sessionId model =
    let
        me =
            Ladder.keyOf sessionId model
    in
    Ladder.sendTo me (FriendsToFrontend (list me model)) model


{-| Any player the app showed me: my opponents and the leaderboard first, then everybody (a search result).
-}
resolve : PlayerKey -> String -> BackendModel -> Maybe PlayerKey
resolve me ref model =
    case Ladder.resolveRef me ref model of
        Just key ->
            Just key

        Nothing ->
            everybody model |> List.Extra.find (\key -> key /= me && Ladder.refOf key == ref)


{-| A player's card. Their other games stay out of it: only mine against them.
-}
details : SessionId -> String -> BackendModel -> Maybe PlayerDetails
details sessionId ref model =
    let
        me =
            Ladder.keyOf sessionId model
    in
    resolve me ref model
        |> Maybe.map
            (\key ->
                let
                    profile =
                        Ladder.profileOf key model
                in
                { ref = ref
                , rating = profile.rating
                , games = profile.games
                , wins = profile.wins
                , draws = profile.draws
                , losses = profile.losses
                , xp = profile.xp
                , curve = profile.curve
                , against = History.against me key model.history
                }
            )


everybody : BackendModel -> List PlayerKey
everybody model =
    List.map AccountKey (SeqDict.keys model.accounts)
        ++ List.map BotKey (SeqDict.keys model.bots)
        ++ (SeqDict.toList model.guests
                |> List.filterMap
                    (\( sessionId, profile ) ->
                        -- a passing visitor is not a player
                        if profile.games > 0 then
                            Just (GuestKey sessionId)

                        else
                            Nothing
                    )
           )


follow : SessionId -> String -> Bool -> BackendModel -> ( BackendModel, Cmd )
follow sessionId ref on model =
    let
        me =
            Ladder.keyOf sessionId model

        mine =
            followedBy me model

        model2 =
            if on then
                case resolve me ref model of
                    Just target ->
                        if List.member target mine || List.length mine >= maxFollowed || Ladder.eitherBlocked me target model then
                            model

                        else
                            { model | follows = SeqDict.insert me (target :: mine) model.follows }

                    Nothing ->
                        model

            else
                setFollowed me (List.filter (\key -> Ladder.refOf key /= ref) mine) model
    in
    ( model2, sendList sessionId model2 )


setFollowed : PlayerKey -> List PlayerKey -> BackendModel -> BackendModel
setFollowed key keys model =
    { model
        | follows =
            if List.isEmpty keys then
                SeqDict.remove key model.follows

            else
                SeqDict.insert key keys model.follows
    }


{-| The players whose pseudo holds the text, the ones it starts first.
-}
search : SessionId -> String -> BackendModel -> List FriendRow
search sessionId text model =
    let
        me =
            Ladder.keyOf sessionId model

        wanted =
            String.toLower (String.trim (String.left 24 text))
    in
    if String.length wanted < 2 then
        []

    else
        everybody model
            |> List.filterMap
                (\key ->
                    let
                        name =
                            String.toLower (Ladder.profileOf key model).name
                    in
                    if key /= me && String.contains wanted name && not (Ladder.eitherBlocked me key model) then
                        Just ( ( if String.startsWith wanted name then 0 else 1, name ), key )

                    else
                        Nothing
                )
            |> List.sortBy Tuple.first
            |> List.take 20
            |> List.map (Tuple.second >> row me model)



-- INVITATIONS: a challenge (Ladder) meant for one player


{-| An invitation is worth ten minutes: after that, the player would find someone gone.
-}
inviteTtlMs : Int
inviteTtlMs =
    10 * 60 * 1000


invite : SessionId -> String -> BackendModel -> ( BackendModel, Cmd )
invite sessionId ref model =
    let
        me =
            Ladder.keyOf sessionId model

        now =
            Effect.Time.posixToMillis model.now
    in
    case ( resolve me ref model, Ladder.inLiveGame me model ) of
        ( Just target, False ) ->
            let
                ( code, model2 ) =
                    Ladder.roll Ladder.codeGenerator model

                ( delay, model3 ) =
                    Ladder.roll (Random.float 3000 9000) model2

                myName =
                    (Ladder.profileOf me model).name

                blocked =
                    Ladder.eitherBlocked me target model

                -- A phone rings at most once a minute for the same inviter
                rings =
                    now - (SeqDict.get me model.invitedAt |> Maybe.withDefault 0) >= 60000

                there =
                    presence target model

                model4 =
                    { model3
                        | challenges =
                            model3.challenges
                                |> SeqDict.filter (\_ challenge -> challenge.from /= me)
                                |> SeqDict.insert code { from = me, fromName = myName, createdAt = model.now, accepter = Nothing, to = Just target }
                        , invitedAt = SeqDict.insert me now model3.invitedAt
                    }
            in
            ( model4
            , Command.batch
                [ Ladder.sendTo me (ChallengeToFrontend (InvitedPlayer (Ladder.profileOf target model).name)) model4
                , if blocked then
                    -- Nobody is told they are blocked: it looks like no answer
                    Command.none

                  else
                    case ( target, there ) of
                        ( BotKey _, PresenceOnline ) ->
                            Effect.Process.sleep (Duration.milliseconds delay) |> Effect.Task.perform (\() -> BotAcceptsDue code)

                        ( BotKey _, _ ) ->
                            Command.none

                        ( _, PresenceOnline ) ->
                            Ladder.sendTo target (ChallengeToFrontend (InvitedBy code myName)) model4

                        ( _, PresencePlaying ) ->
                            Command.none

                        ( _, PresenceAway ) ->
                            if rings then
                                Push.sendToSessions (Ladder.sessionsOf target model4) (Push.inviteNote myName) model4

                            else
                                Command.none
                ]
            )

        _ ->
            ( model, Command.none )


{-| The invitation waiting for a player who opens the app.
-}
pendingInvite : SessionId -> BackendModel -> Cmd
pendingInvite sessionId model =
    let
        me =
            Ladder.keyOf sessionId model
    in
    case
        SeqDict.toList model.challenges
            |> List.Extra.find
                (\( _, challenge ) ->
                    (challenge.to == Just me)
                        && (Effect.Time.posixToMillis model.now - Effect.Time.posixToMillis challenge.createdAt < inviteTtlMs)
                        && not (Ladder.eitherBlocked me challenge.from model)
                )
    of
        Just ( code, challenge ) ->
            if Ladder.inLiveGame me model then
                Command.none

            else
                Ladder.sendTo me (ChallengeToFrontend (InvitedBy code challenge.fromName)) model

        Nothing ->
            Command.none


{-| « Not now »: the inviter is told.
-}
decline : SessionId -> String -> BackendModel -> ( BackendModel, Cmd )
decline sessionId code model =
    let
        me =
            Ladder.keyOf sessionId model
    in
    case SeqDict.get code model.challenges of
        Just challenge ->
            if challenge.to == Just me then
                let
                    model2 =
                        { model | challenges = SeqDict.remove code model.challenges }
                in
                ( model2
                , Command.batch
                    [ Ladder.sendTo challenge.from (ChallengeToFrontend (ChallengeGone ChallengeDeclined)) model2
                    , Ladder.sendTo me (ChallengeToFrontend NoChallenge) model2
                    ]
                )

            else
                ( model, Command.none )

        Nothing ->
            ( model, Ladder.sendTo me (ChallengeToFrontend NoChallenge) model )


botAccepts : String -> BackendModel -> ( BackendModel, Cmd )
botAccepts code model =
    case SeqDict.get code model.challenges of
        Just challenge ->
            case challenge.to of
                Just ((BotKey _) as bot) ->
                    if Ladder.inLiveGame bot model || Ladder.inLiveGame challenge.from model || not (Ladder.isOnline challenge.from model) then
                        ( model, Command.none )

                    else
                        Ladder.startChallenge code challenge bot model

                _ ->
                    ( model, Command.none )

        Nothing ->
            ( model, Command.none )



-- A PLAYER CHANGES KEY


{-| A guest who signs in, an empty account that joins the real one: who they follow and who follows them go along.
-}
carry : PlayerKey -> PlayerKey -> BackendModel -> BackendModel
carry old new model =
    let
        moved =
            List.map
                (\key ->
                    if key == old then
                        new

                    else
                        key
                )
                >> List.Extra.unique

        merged =
            (followedBy new model ++ followedBy old model)
                |> moved
                |> List.filter ((/=) new)
                |> List.take maxFollowed
    in
    { model | follows = model.follows |> SeqDict.remove old |> SeqDict.map (\_ keys -> moved keys) }
        |> setFollowed new merged


{-| An account that is deleted leaves every list.
-}
forget : PlayerKey -> BackendModel -> BackendModel
forget key model =
    { model
        | follows =
            model.follows
                |> SeqDict.remove key
                |> SeqDict.map (\_ keys -> List.filter ((/=) key) keys)
                |> SeqDict.filter (\_ keys -> not (List.isEmpty keys))
        , invitedAt = SeqDict.remove key model.invitedAt
    }
