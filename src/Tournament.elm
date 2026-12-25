module Tournament exposing (carry, forget, handle, medalsOf, stopSearch, tick, viewFor)

{-| The tournament on the server, as in Tamalou (its docs/SPEC.md 7.20): who signed up, who plays whom, the bots that
keep it alive, the standings and the podium. Its rules and its clock are in Tournament.Rules; its games are the
ladder's (Ladder.startTournamentGame), rated, and Ladder.finish counts them.

People always meet first: whoever searches is given another person who searches, whatever their ratings, and a bot
only after a few seconds alone. Eleven bots play each tournament from its start to its last minutes, one game after
the other, and others pass by. A game between two of them is only its end, worked out from their strength when it is
due: they are busy meanwhile, their ratings and records move like after any game, and nothing tells them from people.
No bot signs up before the start: the names in the list then are who really comes.

Everything happens on the ladder's tick, once a second; between two tournaments it only compares two numbers.

-}

import Duration
import Effect.Command as Command exposing (BackendOnly, Command)
import Effect.Lamdera exposing (ClientId, SessionId)
import Effect.Time
import Friends
import GameLogic
import Id exposing (Id(..))
import Ladder
import List.Extra
import Push
import Random
import SeqDict exposing (SeqDict)
import Tournament.Rules as Rules
import Types exposing (..)
import UUID


type alias Cmd =
    Command BackendOnly ToFrontend BackendMsg


{-| How many bots play a tournament from start to end (Tamalou's number): an odd one, so one at least always waits and
the pairs change.
-}
regularsCount : Int
regularsCount =
    11


{-| The standings show the first ten, and me.
-}
rowsShown : Int
rowsShown =
    10


nowMs : BackendModel -> Int
nowMs model =
    Effect.Time.posixToMillis model.now


andThen : (BackendModel -> ( BackendModel, Cmd )) -> ( BackendModel, Cmd ) -> ( BackendModel, Cmd )
andThen next ( model, cmd ) =
    let
        ( model2, cmd2 ) =
            next model
    in
    ( model2, Command.batch [ cmd, cmd2 ] )


setState : (TournamentState -> TournamentState) -> BackendModel -> BackendModel
setState change model =
    { model | tournament = change model.tournament }


{-| In the standings, with no game yet, as on Lichess.
-}
enter : PlayerKey -> BackendModel -> BackendModel
enter key model =
    if SeqDict.member key model.tournament.rows then
        model

    else
        setState (\state -> { state | rows = SeqDict.insert key (Rules.joined (nowMs model)) state.rows }) model



-- WHAT A PLAYER ASKS


handle : SessionId -> ClientId -> TournamentOp -> BackendModel -> ( BackendModel, Cmd )
handle sessionId clientId op model0 =
    let
        model =
            Ladder.ensureGuest sessionId model0

        me =
            Ladder.keyOf sessionId model

        number =
            model.tournament.number

        answer m =
            ( m, send Nothing m me )
    in
    case op of
        TournamentInfo ->
            ( model, Effect.Lamdera.sendToFrontend clientId (TournamentToFrontend (viewFor me Nothing model)) )

        TournamentStop ->
            answer (stopSearch me model)

        TournamentJoin ->
            if Rules.closing number (nowMs model) then
                answer model

            else
                answer (enter me model)

        TournamentPlay ->
            if Ladder.liveGameOf me model /= Nothing then
                -- Their game in progress comes back
                Ladder.join sessionId model

            else if Rules.open number (nowMs model) then
                let
                    ( waitMs, model2 ) =
                        Ladder.roll (Random.int 4000 11000) model

                    ( model3, leaveCmd ) =
                        if Ladder.isQueued me model2 then
                            Ladder.leave sessionId model2

                        else
                            ( model2, Command.none )

                    search state =
                        if List.any (\entry -> entry.player == me) state.searching then
                            state

                        else
                            { state | searching = state.searching ++ [ { player = me, botAt = nowMs model + waitMs } ] }
                in
                ( model3 |> enter me |> setState search, leaveCmd )
                    |> andThen pairPeople
                    |> andThen answer

            else
                -- Too late, or too early: the page says so
                answer model


stopSearch : PlayerKey -> BackendModel -> BackendModel
stopSearch key =
    setState (\state -> { state | searching = List.filter (\entry -> entry.player /= key) state.searching })


send : Maybe TournamentNotice -> BackendModel -> PlayerKey -> Cmd
send notice model key =
    if Ladder.isOnline key model then
        Ladder.sendTo key (TournamentToFrontend (viewFor key notice model)) model

    else
        Command.none


viewFor : PlayerKey -> Maybe TournamentNotice -> BackendModel -> TournamentView
viewFor me notice model =
    let
        state =
            model.tournament

        line place key row =
            let
                profile =
                    Ladder.profileOf key model
            in
            { place = place
            , ref =
                if key == me then
                    ""

                else
                    Ladder.refOf key
            , name = profile.name
            , rating = profile.rating
            , points = row.points
            , games = row.games
            , streak = row.streak
            , sheet = row.sheet
            , isMe = key == me
            }

        standings =
            Rules.inOrder state.rows |> List.indexedMap (\index ( key, row ) -> ( index + 1, key, row ))

        toLine ( place, key, row ) =
            line place key row
    in
    { number = state.number
    , now = nowMs model
    , players = List.length standings
    , top = List.take rowsShown standings |> List.map toLine
    , me = List.Extra.find (\( _, key, _ ) -> key == me) standings |> Maybe.map toLine
    , searching = List.any (\entry -> entry.player == me) state.searching
    , previous =
        state.previous
            |> Maybe.map
                (\past ->
                    { number = past.number
                    , players = past.players
                    , podium =
                        List.map
                            (\seat -> line seat.place seat.player { points = seat.points, games = seat.games, streak = 0, sheet = "" })
                            past.podium
                    , me = SeqDict.get me past.people
                    }
                )
    , medals = medalsOf me model
    , notice = notice
    }


medalsOf : PlayerKey -> BackendModel -> Medals
medalsOf key model =
    SeqDict.get key model.tournament.medals |> Maybe.withDefault { gold = 0, silver = 0, bronze = 0 }



-- THE CLOCK


tick : BackendModel -> ( BackendModel, Cmd )
tick model =
    let
        now =
            nowMs model

        state =
            model.tournament
    in
    if now >= Rules.endMs state.number then
        finishTables model |> andThen (roll (Rules.numberAt now)) |> andThen tick

    else if now < Rules.startMs state.number then
        if not state.called && now >= Rules.startMs state.number - Rules.callBeforeMs then
            call model

        else
            finishTables model

    else if now < Rules.stopMs state.number then
        finishTables model
            |> andThen pairPeople
            |> andThen fillWithBots
            |> andThen (\m -> ( m |> drawRegulars |> seatRegulars |> seatPassers, Command.none ))

    else if List.isEmpty state.searching then
        finishTables model

    else
        -- Its last minutes: nobody searches any more
        finishTables model
            |> andThen
                (\m ->
                    let
                        m2 =
                            setState (\s -> { s | searching = [] }) m
                    in
                    ( m2, List.map (.player >> send Nothing m2) state.searching |> Command.batch )
                )


{-| Ten minutes before the start, those who signed up are told, once: in the app, or on their phones when they are away.
-}
call : BackendModel -> ( BackendModel, Cmd )
call model =
    let
        model2 =
            setState (\state -> { state | called = True }) model

        tell key =
            if Ladder.isOnline key model2 then
                send (Just TournamentSoon) model2 key

            else
                Push.sendToSessions (Ladder.sessionsOf key model2) Push.tournamentNote model2
    in
    ( model2, SeqDict.keys model2.tournament.rows |> List.map tell |> Command.batch )


{-| A tournament is over: its podium (the first three with points) gets its medals, everybody who played in it hears
their place, and the page turns to the next one. Whoever signed up and played no game did not take part.
-}
roll : Int -> BackendModel -> ( BackendModel, Cmd )
roll next model =
    let
        state =
            model.tournament

        played =
            Rules.inOrder state.rows
                |> List.filter (\( _, row ) -> row.games > 0)
                |> List.indexedMap (\index ( key, row ) -> { player = key, place = index + 1, points = row.points, games = row.games })

        podium =
            List.take 3 played |> List.filter (\seat -> seat.points > 0)

        people =
            List.filter (\seat -> not (isBot seat.player)) played

        model2 =
            { model
                | tournament =
                    { state
                        | number = next
                        , rows = SeqDict.empty
                        , called = False
                        , searching = []
                        , regulars = SeqDict.empty
                        , previous =
                            if List.isEmpty played then
                                state.previous

                            else
                                Just
                                    { number = state.number
                                    , players = List.length played
                                    , podium = podium
                                    , people = people |> List.map (\seat -> ( seat.player, { place = seat.place, points = seat.points } )) |> SeqDict.fromList
                                    }
                        , medals = List.foldl (\seat -> SeqDict.update seat.player (addMedal seat.place >> Just)) state.medals podium
                    }
            }
    in
    ( model2
    , people
        |> List.map (\seat -> send (Just (TournamentOver state.number seat.place (List.length played))) model2 seat.player)
        |> Command.batch
    )


addMedal : Int -> Maybe Medals -> Medals
addMedal place maybeMedals =
    let
        medals =
            Maybe.withDefault { gold = 0, silver = 0, bronze = 0 } maybeMedals
    in
    case place of
        1 ->
            { medals | gold = medals.gold + 1 }

        2 ->
            { medals | silver = medals.silver + 1 }

        _ ->
            { medals | bronze = medals.bronze + 1 }


isBot : PlayerKey -> Bool
isBot key =
    case key of
        BotKey _ ->
            True

        _ ->
            False



-- WHO PLAYS WHOM


{-| Two people who search always meet, whatever their ratings: someone other than their last opponent when there is a
choice, then the closest rating. Whoever left the app or started another game meanwhile no longer searches.
-}
pairPeople : BackendModel -> ( BackendModel, Cmd )
pairPeople model0 =
    if List.isEmpty model0.tournament.searching then
        ( model0, Command.none )

    else
        let
            model =
                setState
                    (\state ->
                        { state
                            | searching =
                                List.filter
                                    (\entry -> Ladder.isOnline entry.player model0 && not (Ladder.inLiveGame entry.player model0))
                                    state.searching
                        }
                    )
                    model0
        in
        case findPair model model.tournament.searching of
            Just ( a, b ) ->
                start a b model |> andThen pairPeople

            Nothing ->
                ( model, Command.none )


findPair : BackendModel -> List TournamentSearch -> Maybe ( PlayerKey, PlayerKey )
findPair model entries =
    case entries of
        first :: rest ->
            let
                last =
                    lastOpponent first.player model

                rating key =
                    (Ladder.profileOf key model).rating.value

                worst key =
                    ( if last == Just key then
                        1

                      else
                        0
                    , abs (rating key - rating first.player)
                    )
            in
            case
                List.map .player rest
                    |> List.filter (\key -> not (Ladder.eitherBlocked first.player key model))
                    |> List.Extra.minimumBy worst
            of
                Just second ->
                    Just ( first.player, second )

                Nothing ->
                    findPair model rest

        [] ->
            Nothing


lastOpponent : PlayerKey -> BackendModel -> Maybe PlayerKey
lastOpponent key model =
    Ladder.lastEndedGameOf key model
        |> Maybe.map
            (\game ->
                if game.x.player == key then
                    game.o.player

                else
                    game.x.player
            )


start : PlayerKey -> PlayerKey -> BackendModel -> ( BackendModel, Cmd )
start a b model =
    model
        |> stopSearch a
        |> stopSearch b
        |> enter a
        |> enter b
        |> Ladder.startTournamentGame model.tournament.number a b


{-| Nobody else searches: after a few seconds, a bot. One that plays this tournament and is between two games when its
rating is close enough, else one of the ladder's, who comes in.
-}
fillWithBots : BackendModel -> ( BackendModel, Cmd )
fillWithBots model =
    case List.Extra.find (\entry -> entry.botAt <= nowMs model) model.tournament.searching of
        Just { player } ->
            let
                last =
                    lastOpponent player model

                rating key =
                    (Ladder.profileOf key model).rating.value

                fits bot =
                    (last /= Just bot)
                        && (abs (rating bot - rating player) <= 350)
                        && not (Ladder.inLiveGame bot model)
                        && not (Ladder.eitherBlocked player bot model)

                ( found, model2 ) =
                    case SeqDict.keys model.tournament.regulars |> List.map BotKey |> List.filter fits of
                        first :: rest ->
                            Ladder.roll (Random.uniform first rest) model |> Tuple.mapFirst Just

                        [] ->
                            Ladder.pickBot player model |> Tuple.mapFirst (Maybe.map BotKey)
            in
            case found of
                Just bot ->
                    start player bot model2 |> andThen fillWithBots

                Nothing ->
                    -- No bot is free: a little later
                    ( setState
                        (\state ->
                            { state
                                | searching =
                                    List.map
                                        (\entry ->
                                            if entry.player == player then
                                                { entry | botAt = nowMs model + 3000 }

                                            else
                                                entry
                                        )
                                        state.searching
                            }
                        )
                        model2
                    , Command.none
                    )

        Nothing ->
            ( model, Command.none )



-- THE BOTS AMONG THEMSELVES


{-| At its start, the bots that will play it all along, others each time. They do not all sit down in the same second.
-}
drawRegulars : BackendModel -> BackendModel
drawRegulars model =
    if SeqDict.isEmpty model.tournament.regulars then
        let
            bots =
                SeqDict.keys model.bots

            ( draws, model2 ) =
                Ladder.roll (Random.list (List.length bots) (Random.pair (Random.float 0 1) (Random.int 1000 50000))) model
        in
        setState
            (\state ->
                { state
                    | regulars =
                        List.map2 (\botId ( order, wait ) -> ( order, ( botId, nowMs model + wait ) )) bots draws
                            |> List.sortBy Tuple.first
                            |> List.take regularsCount
                            |> List.map Tuple.second
                            |> SeqDict.fromList
                }
            )
            model2

    else
        model


{-| The regulars that are ready sit down two by two.
-}
seatRegulars : BackendModel -> BackendModel
seatRegulars model =
    let
        ready =
            SeqDict.toList model.tournament.regulars
                |> List.filter
                    (\( botId, at ) ->
                        (at <= nowMs model)
                            && not (Ladder.inLiveGame (BotKey botId) model)
                            -- A moment after a game against a person too
                            && (nowMs model - Effect.Time.posixToMillis (Ladder.profileOf (BotKey botId) model).lastSeen >= 10000)
                    )
                |> List.map Tuple.first
    in
    case ready of
        first :: second :: rest ->
            let
                ( opponent, model2 ) =
                    Ladder.roll (Random.uniform second rest) model
            in
            seatRegulars (sit first opponent model2)

        _ ->
            model


{-| Beside them, bots pass by for a game, one pair at a time: two that are there at this moment (Friends.presence), of
close ratings. A new pair comes within the minute, now and then.
-}
seatPassers : BackendModel -> BackendModel
seatPassers model =
    let
        isRegular botId =
            SeqDict.member botId model.tournament.regulars

        ( chance, model2 ) =
            Ladder.roll (Random.int 1 40) model
    in
    if chance > 1 || List.any (\table -> not (isRegular table.x || isRegular table.o)) model.tournament.tables then
        model2

    else
        let
            rating botId =
                (Ladder.profileOf (BotKey botId) model2).rating.value

            there =
                SeqDict.keys model2.bots
                    |> List.filter (\botId -> not (isRegular botId) && Friends.presence (BotKey botId) model2 == PresenceOnline)
        in
        case there of
            first :: rest ->
                let
                    ( passer, model3 ) =
                        Ladder.roll (Random.uniform first rest) model2
                in
                case List.filter (\botId -> botId /= passer && abs (rating botId - rating passer) <= 150) there of
                    second :: others ->
                        let
                            ( opponent, model4 ) =
                                Ladder.roll (Random.uniform second others) model3
                        in
                        sit passer opponent model4

                    [] ->
                        model3

            [] ->
                model2


{-| A game between two bots begins. It lasts what a game of the ladder does (Rules.stopBeforeMs), a bit less than one
between two slow people.
-}
sit : String -> String -> BackendModel -> BackendModel
sit x o model =
    let
        ( lasts, model2 ) =
            Ladder.roll (Random.int 120000 280000) model
    in
    model2
        |> enter (BotKey x)
        |> enter (BotKey o)
        |> setState
            (\state ->
                { state | tables = { number = state.number, x = x, o = o, endsAt = nowMs model + lasts } :: state.tables }
            )


finishTables : BackendModel -> ( BackendModel, Cmd )
finishTables model =
    case List.partition (\table -> table.endsAt <= nowMs model) model.tournament.tables of
        ( [], _ ) ->
            ( model, Command.none )

        ( over, others ) ->
            ( setState (\state -> { state | tables = others }) model, Command.none )
                |> (\start0 -> List.foldl (\table -> andThen (finishTable table)) start0 over)


{-| The end of a game between two bots, drawn from their strength (not from their ratings, which would then drift with
nothing to hold them). Ladder.finish rates it and counts it like any other game; it is not kept, there is no move to
watch.
-}
finishTable : TournamentTable -> BackendModel -> ( BackendModel, Cmd )
finishTable table model =
    let
        gap =
            strengthOf table.o model - strengthOf table.x model

        expected =
            1 / (1 + 10 ^ (gap / 400))

        ( result, model2 ) =
            Ladder.roll
                (Random.map5
                    (\draw win ( uuid, winnerBoards ) loserBoards rests ->
                        { winner =
                            if draw < 0.08 then
                                Nothing

                            else if win < expected then
                                Just X

                            else
                                Just O
                        , id = Id uuid
                        , winnerBoards = winnerBoards
                        , loserBoards = loserBoards
                        , rests = rests
                        }
                    )
                    (Random.float 0 1)
                    (Random.float 0 1)
                    (Random.pair UUID.generator (Random.int 3 5))
                    (Random.int 1 3)
                    (Random.pair (Random.int 10000 40000) (Random.int 10000 40000))
                )
                model

        won side =
            if result.winner == Just side then
                result.winnerBoards

            else
                result.loserBoards

        emptyPlay =
            Ladder.emptyPlay

        board winner =
            let
                empty =
                    GameLogic.emptySmallBoard
            in
            { empty | winner = winner }

        seat botId =
            let
                profile =
                    Ladder.profileOf (BotKey botId) model2
            in
            { player = BotKey botId, name = profile.name, ratingBefore = profile.rating, missedInARow = 0 }

        game =
            { id = result.id
            , x = seat table.x
            , o = seat table.o
            , play =
                { emptyPlay
                    | winner = result.winner
                    , boards = List.repeat (won X) (board (Just X)) ++ List.repeat (won O) (board (Just O))
                }
            , moveHistory = []

            -- When it began, as far as its curve can tell (Curve.add): two or three minutes ago
            , startedAt = Effect.Time.millisToPosix (nowMs model - 110000 - 2 * Tuple.first result.rests)
            , turnDeadline = model.now
            , ending = Nothing
            , rated = True
            , tournament = Just { number = table.number, x = Nothing, o = Nothing }
            }

        ( model3, cmd ) =
            Ladder.finish game result.winner ByBoard model2

        readyAt botId rest =
            SeqDict.update botId (Maybe.map (\_ -> nowMs model + rest))
    in
    ( { model3 | finishedGames = model2.finishedGames }
        |> setState
            (\state ->
                { state
                    | regulars =
                        state.regulars
                            |> readyAt table.x (Tuple.first result.rests)
                            |> readyAt table.o (Tuple.second result.rests)
                }
            )
    , cmd
    )


{-| A bot's strength on the rating's scale, read back from how it plays (Ladder.personaFor, whose bots start at
900 + 1200 times their strength).
-}
strengthOf : String -> BackendModel -> Float
strengthOf botId model =
    case SeqDict.get botId model.bots of
        Just { persona } ->
            let
                share =
                    if persona.depth >= 4 then
                        0.75 + (0.08 - persona.slip) / 0.28

                    else if persona.depth == 3 then
                        0.5 + (0.15 - persona.slip) / 0.4

                    else if persona.paceMinMs >= 1000 then
                        0.25 + (0.3 - persona.slip) / 0.4

                    else
                        0.45 - persona.slip
            in
            900 + 1200 * clamp 0 1 share

        Nothing ->
            1500



-- A PLAYER CHANGES KEY


{-| A guest who signs in, an empty account that joins the real one: their row, their place and their medals go along.
Two rows do not add up (the account may be playing on another device): the better one stays.
-}
carry : PlayerKey -> PlayerKey -> BackendModel -> BackendModel
carry old new model =
    let
        renamed key =
            if key == old then
                new

            else
                key

        move : (a -> a -> a) -> SeqDict PlayerKey a -> SeqDict PlayerKey a
        move merge dict =
            case ( SeqDict.get old dict, SeqDict.get new dict ) of
                ( Just a, Just b ) ->
                    dict |> SeqDict.remove old |> SeqDict.insert new (merge a b)

                ( Just a, Nothing ) ->
                    dict |> SeqDict.remove old |> SeqDict.insert new a

                ( Nothing, _ ) ->
                    dict

        better a b =
            if ( -a.points, a.games ) < ( -b.points, b.games ) then
                a

            else
                b

        sooner a b =
            if a.place < b.place then
                a

            else
                b
    in
    setState
        (\state ->
            { state
                | rows = move better state.rows
                , searching =
                    List.map (\entry -> { entry | player = renamed entry.player }) state.searching
                        |> List.Extra.uniqueBy .player
                , medals =
                    move
                        (\a b -> { gold = a.gold + b.gold, silver = a.silver + b.silver, bronze = a.bronze + b.bronze })
                        state.medals
                , previous =
                    state.previous
                        |> Maybe.map
                            (\past ->
                                { past
                                    | podium = List.map (\seat -> { seat | player = renamed seat.player }) past.podium
                                    , people = move sooner past.people
                                }
                            )
            }
        )
        model


{-| An account that is deleted leaves the standings, the podium and its medals.
-}
forget : PlayerKey -> BackendModel -> BackendModel
forget key model =
    stopSearch key model
        |> setState
            (\state ->
                { state
                    | rows = SeqDict.remove key state.rows
                    , medals = SeqDict.remove key state.medals
                    , previous =
                        state.previous
                            |> Maybe.map
                                (\past ->
                                    { past
                                        | podium = List.filter (\seat -> seat.player /= key) past.podium
                                        , people = SeqDict.remove key past.people
                                    }
                                )
                }
            )
