module Ladder exposing
    ( abandon
    , codeGenerator
    , emptyPlay
    , finish
    , pickBot
    , startTournamentGame
    , eitherBlocked
    , isOnline
    , profileOf
    , resolveRef
    , roll
    , sendTo
    , startChallenge
    , acceptChallenge
    , block
    , cancelChallenge
    , createChallenge
    , connected
    , disconnected
    , ensureGuest
    , inLiveGame
    , isQueued
    , join
    , keyOf
    , leaderboard
    , leave
    , liveGameOf
    , lastEndedGameOf
    , move
    , myProfile
    , profileMessage
    , refOf
    , report
    , sessionsOf
    , takenNames
    , toFrontendGame
    , tick
    , botMoveDue
    , rename
    )

{-| The online ladder, as in Makhos and Tamalou: everybody plays at once as a
guest with a pseudo and a Glicko-2 rating; the queue pairs players of close
ratings, its window widening with the wait; when nobody fits, one of the bots
takes the seat after a few seconds, so a game always starts. Bots have
pseudos, ratings and records like everybody, and nothing tells them apart.

Each move has a 30 s turn timer. When it runs out the server plays for the
player; a second miss in a row, or a miss while the player's devices are all
gone, loses the game.

-}

import Admins
import Bot
import Crypto.Hash
import Curve
import Duration
import Effect.Command as Command exposing (BackendOnly, Command)
import Effect.Lamdera exposing (ClientId, SessionId)
import Effect.Process
import Effect.Task
import Effect.Time
import GameLogic
import History
import Id exposing (GameId, Id(..))
import List.Extra
import Levels
import Names
import Random exposing (Generator)
import Rating exposing (Rating)
import SeqDict exposing (SeqDict)
import Push
import Set exposing (Set)
import Tournament.Rules
import Types exposing (..)
import UUID


type alias Cmd =
    Command BackendOnly ToFrontend BackendMsg



-- SETTINGS


turnMs : Int
turnMs =
    30000


botPoolSize : Int
botPoolSize =
    120


{-| Finished games are kept a day, so a player who reconnects sees how it ended.
-}
keepFinishedMs : Int
keepFinishedMs =
    24 * 3600 * 1000


leaderboardWindowMs : Int
leaderboardWindowMs =
    7 * 24 * 3600 * 1000



-- IDENTITY


keyOf : SessionId -> BackendModel -> PlayerKey
keyOf sessionId model =
    case SeqDict.get sessionId model.signedIn of
        Just accountId ->
            AccountKey accountId

        Nothing ->
            GuestKey sessionId


{-| A player's public reference, what the app gets to name another player (a
report, a block): a hash of who they are, so a guest's session id never
leaves the server, and nothing tells a bot from a person.
-}
refOf : PlayerKey -> String
refOf key =
    Crypto.Hash.sha256
        ("morpion-player:"
            ++ (case key of
                    GuestKey sessionId ->
                        "g:" ++ Effect.Lamdera.sessionIdToString sessionId

                    AccountKey accountId ->
                        "a:" ++ accountId

                    BotKey botId ->
                        "b:" ++ botId
               )
        )
        |> String.left 24


nowMs : BackendModel -> Int
nowMs model =
    Effect.Time.posixToMillis model.now


roll : Generator a -> BackendModel -> ( a, BackendModel )
roll generator model =
    let
        ( value, seed ) =
            Random.step generator model.seed
    in
    ( value, { model | seed = seed } )


newProfile : String -> Effect.Time.Posix -> PlayerProfile
newProfile name now =
    { name = name
    , rating = Rating.initial
    , games = 0
    , wins = 0
    , draws = 0
    , losses = 0
    , lastSeen = now
    , xp = 0
    , xpDay = 0
    , curve = []
    }


takenNames : BackendModel -> Set String
takenNames model =
    List.map (.profile >> .name >> String.toLower) (SeqDict.values model.accounts)
        ++ List.map (.profile >> .name >> String.toLower) (SeqDict.values model.bots)
        |> Set.fromList


{-| A pseudo nobody signed in or bot already has.
-}
freshPseudo : BackendModel -> ( String, BackendModel )
freshPseudo model =
    let
        taken =
            takenNames model

        attempt tries m =
            let
                ( name, m2 ) =
                    roll Names.pseudo m
            in
            if (Names.isAcceptable name && not (Set.member (String.toLower name) taken)) || tries > 20 then
                ( name, m2 )

            else
                attempt (tries + 1) m2
    in
    attempt 0 model


ensureGuest : SessionId -> BackendModel -> BackendModel
ensureGuest sessionId model =
    if SeqDict.member sessionId model.signedIn || SeqDict.member sessionId model.guests then
        model

    else
        let
            ( name, model2 ) =
                freshPseudo model
        in
        { model2 | guests = SeqDict.insert sessionId (newProfile name model.now) model2.guests }


profileOf : PlayerKey -> BackendModel -> PlayerProfile
profileOf key model =
    (case key of
        GuestKey sessionId ->
            SeqDict.get sessionId model.guests

        AccountKey accountId ->
            SeqDict.get accountId model.accounts |> Maybe.map .profile

        BotKey botId ->
            SeqDict.get botId model.bots |> Maybe.map .profile
    )
        |> Maybe.withDefault (newProfile "?" model.now)


setProfile : PlayerKey -> PlayerProfile -> BackendModel -> BackendModel
setProfile key profile model =
    case key of
        GuestKey sessionId ->
            { model | guests = SeqDict.insert sessionId profile model.guests }

        AccountKey accountId ->
            { model | accounts = SeqDict.update accountId (Maybe.map (\account -> { account | profile = profile })) model.accounts }

        BotKey botId ->
            { model | bots = SeqDict.update botId (Maybe.map (\bot -> { bot | profile = profile })) model.bots }


sessionsOf : PlayerKey -> BackendModel -> List SessionId
sessionsOf key model =
    case key of
        GuestKey sessionId ->
            [ sessionId ]

        AccountKey accountId ->
            SeqDict.get accountId model.accounts |> Maybe.map .sessions |> Maybe.withDefault []

        BotKey _ ->
            []


sendTo : PlayerKey -> ToFrontend -> BackendModel -> Cmd
sendTo key message model =
    sessionsOf key model
        |> List.map (\sessionId -> Effect.Lamdera.sendToFrontends sessionId message)
        |> Command.batch


isOnline : PlayerKey -> BackendModel -> Bool
isOnline key model =
    case key of
        BotKey _ ->
            True

        _ ->
            sessionsOf key model
                |> List.any (\sessionId -> SeqDict.get sessionId model.connections |> Maybe.map (not << List.isEmpty) |> Maybe.withDefault False)


myProfile : SessionId -> BackendModel -> MyProfile
myProfile sessionId model =
    let
        key =
            keyOf sessionId model

        profile =
            profileOf key model
    in
    { name = profile.name
    , rating = profile.rating
    , games = profile.games
    , wins = profile.wins
    , draws = profile.draws
    , losses = profile.losses
    , xp = profile.xp
    , curve = profile.curve
    , signedIn = SeqDict.member sessionId model.signedIn
    , rank =
        leaderboardEntries model
            |> List.Extra.findIndex (\( k, _ ) -> k == key)
            |> Maybe.map ((+) 1)
    , blocked = blocksOf key model
    , admin =
        case key of
            AccountKey accountId ->
                Admins.isAdminAccount accountId model

            _ ->
                False
    , apple =
        case key of
            AccountKey accountId ->
                List.member accountId (SeqDict.values model.appleIds)

            _ ->
                False
    , hasPassword =
        case key of
            AccountKey accountId ->
                SeqDict.get accountId model.accounts |> Maybe.map (\account -> account.password /= NoPassword) |> Maybe.withDefault True

            _ ->
                True
    }


profileMessage : SessionId -> BackendModel -> ToFrontend
profileMessage sessionId model =
    ProfileToFrontend (myProfile sessionId model)


notifyProfile : PlayerKey -> BackendModel -> Cmd
notifyProfile key model =
    sessionsOf key model
        |> List.map (\sessionId -> Effect.Lamdera.sendToFrontends sessionId (profileMessage sessionId model))
        |> Command.batch


touch : PlayerKey -> BackendModel -> BackendModel
touch key model =
    let
        profile =
            profileOf key model
    in
    setProfile key { profile | lastSeen = model.now } model


rename : SessionId -> String -> BackendModel -> Result AccountError ( BackendModel, Cmd )
rename sessionId wanted model =
    let
        key =
            keyOf sessionId model

        profile =
            profileOf key model

        name =
            Names.normalize wanted

        taken =
            takenNames model |> Set.remove (String.toLower profile.name)
    in
    if not (Names.isAcceptable name) then
        Err BadName

    else if Set.member (String.toLower name) taken then
        Err NameTaken

    else
        let
            model2 =
                setProfile key { profile | name = name } model
        in
        Ok ( model2, notifyProfile key model2 )



-- CONNECTIONS


connected : SessionId -> ClientId -> BackendModel -> ( BackendModel, Cmd )
connected sessionId clientId model0 =
    let
        model =
            ensureGuest sessionId model0
                |> (\m ->
                        { m
                            | connections =
                                SeqDict.update sessionId
                                    (\ids -> Just (clientId :: List.filter ((/=) clientId) (Maybe.withDefault [] ids)))
                                    m.connections
                        }
                   )

        key =
            keyOf sessionId model

        model2 =
            touch key model
    in
    case waitingChallenge key model2 of
        Just ( code, challenge, accepter ) ->
            -- A friend opened this player's link while they were away: the game starts now
            let
                ( model3, cmd ) =
                    startChallenge code challenge accepter model2
            in
            ( model3, Command.batch [ Effect.Lamdera.sendToFrontend clientId (profileMessage sessionId model3), cmd ] )

        Nothing ->
            connectedHelp sessionId clientId key model2


connectedHelp : SessionId -> ClientId -> PlayerKey -> BackendModel -> ( BackendModel, Cmd )
connectedHelp sessionId clientId key model2 =
    ( model2
    , Command.batch
        [ Effect.Lamdera.sendToFrontend clientId (profileMessage sessionId model2)
        , case myChallenge key model2 of
            Just ( code, _ ) ->
                Effect.Lamdera.sendToFrontend clientId (ChallengeToFrontend (MyChallenge code))

            Nothing ->
                Command.none
        , Effect.Lamdera.sendToFrontend clientId (MatchmakingToFrontend (isQueued key model2))
        , case liveGameOf key model2 of
            Just game ->
                Command.batch
                    [ sendGameToClient clientId key game model2
                    , sendToOpponent key game model2
                    ]

            Nothing ->
                -- It may have ended while this player was cut off: their screen still shows it running, its clock at 0
                case lastEndedGameOf key model2 of
                    Just game ->
                        sendGameToClient clientId key game model2

                    Nothing ->
                        Command.none
        ]
    )


disconnected : SessionId -> ClientId -> BackendModel -> ( BackendModel, Cmd )
disconnected sessionId clientId model =
    let
        connections =
            SeqDict.update sessionId
                (Maybe.andThen
                    (\ids ->
                        case List.filter ((/=) clientId) ids of
                            [] ->
                                Nothing

                            rest ->
                                Just rest
                    )
                )
                model.connections

        model2 =
            { model | connections = connections }

        key =
            keyOf sessionId model2
    in
    if isOnline key model2 then
        ( model2, Command.none )

    else
        -- Gone: out of the queue; a live game waits for the turn timer
        ( { model2 | queue = List.filter (\entry -> entry.player /= key) model2.queue }
        , case liveGameOf key model2 of
            Just game ->
                sendToOpponent key game model2

            Nothing ->
                Command.none
        )


sendToOpponent : PlayerKey -> ServerGame -> BackendModel -> Cmd
sendToOpponent key game model =
    let
        other =
            if game.x.player == key then
                game.o.player

            else
                game.x.player
    in
    sendGameTo other game model



-- QUEUE


isQueued : PlayerKey -> BackendModel -> Bool
isQueued key model =
    List.any (\entry -> entry.player == key) model.queue


liveGameOf : PlayerKey -> BackendModel -> Maybe ServerGame
liveGameOf key model =
    SeqDict.values model.games
        |> List.Extra.find (\game -> game.x.player == key || game.o.player == key)


{-| The player's latest finished game, while it is kept (keepFinishedMs).
-}
lastEndedGameOf : PlayerKey -> BackendModel -> Maybe ServerGame
lastEndedGameOf key model =
    SeqDict.values model.finishedGames
        |> List.filter (\game -> game.x.player == key || game.o.player == key)
        |> List.Extra.maximumBy (\game -> Effect.Time.posixToMillis game.startedAt)


inLiveGame : PlayerKey -> BackendModel -> Bool
inLiveGame key model =
    liveGameOf key model /= Nothing || Tournament.Rules.playsNow key model.tournament


join : SessionId -> BackendModel -> ( BackendModel, Cmd )
join sessionId model0 =
    let
        model =
            ensureGuest sessionId model0

        key =
            keyOf sessionId model
    in
    case liveGameOf key model of
        Just game ->
            ( model, sendGameTo key game model )

        Nothing ->
            if isQueued key model then
                ( model, sendTo key (MatchmakingToFrontend True) model )

            else
                let
                    ( waitMs, model2 ) =
                        roll (Random.int 4000 11000) model

                    entry =
                        { player = key
                        , session = sessionId
                        , since = model.now
                        , botAt = Effect.Time.millisToPosix (nowMs model + waitMs)
                        }

                    model3 =
                        touch key { model2 | queue = model2.queue ++ [ entry ] }

                    ( model4, cmd ) =
                        matchmake model3
                in
                ( model4, Command.batch [ sendTo key (MatchmakingToFrontend (isQueued key model4)) model4, cmd ] )


leave : SessionId -> BackendModel -> ( BackendModel, Cmd )
leave sessionId model =
    let
        key =
            keyOf sessionId model
    in
    ( { model | queue = List.filter (\entry -> entry.player /= key) model.queue }
    , sendTo key (MatchmakingToFrontend False) model
    )


{-| Two humans fit when their ratings are within a window that grows with the
longer wait: 150 points, plus 50 a second, up to 500.
-}
compatible : BackendModel -> QueueEntry -> QueueEntry -> Bool
compatible model a b =
    let
        waited entry =
            (nowMs model - Effect.Time.posixToMillis entry.since) // 1000

        window =
            min 500 (150 + 50 * max (waited a) (waited b))

        gap =
            abs ((profileOf a.player model).rating.value - (profileOf b.player model).rating.value)
    in
    a.player /= b.player && gap <= toFloat window && not (eitherBlocked a.player b.player model)


matchmake : BackendModel -> ( BackendModel, Cmd )
matchmake model =
    case findPair model model.queue of
        Just ( a, b ) ->
            let
                ( model2, cmd ) =
                    startGame True a.player b.player { model | queue = List.filter (\entry -> entry.player /= a.player && entry.player /= b.player) model.queue }

                ( model3, cmd2 ) =
                    matchmake model2
            in
            ( model3, Command.batch [ cmd, cmd2 ] )

        Nothing ->
            ( model, Command.none )


findPair : BackendModel -> List QueueEntry -> Maybe ( QueueEntry, QueueEntry )
findPair model entries =
    case entries of
        first :: rest ->
            case List.Extra.find (compatible model first) rest of
                Just second ->
                    Just ( first, second )

                Nothing ->
                    findPair model rest

        [] ->
            Nothing


{-| Entries whose bot time has come get a bot near their rating.
-}
fillWithBots : BackendModel -> ( BackendModel, Cmd )
fillWithBots model =
    case List.Extra.find (\entry -> Effect.Time.posixToMillis entry.botAt <= nowMs model) model.queue of
        Just entry ->
            let
                model2 =
                    { model | queue = List.filter (\e -> e.player /= entry.player) model.queue }

                ( maybeBot, model3 ) =
                    pickBot entry.player model2
            in
            case maybeBot of
                Just botId ->
                    let
                        ( model4, cmd ) =
                            startGame True entry.player (BotKey botId) model3

                        ( model5, cmd2 ) =
                            fillWithBots model4
                    in
                    ( model5, Command.batch [ cmd, cmd2 ] )

                Nothing ->
                    -- No free bot (should not happen with the pool size): wait a little more
                    ( { model | queue = List.map (\e -> if e.player == entry.player then { e | botAt = Effect.Time.millisToPosix (nowMs model + 3000) } else e) model.queue }
                    , Command.none
                    )

        Nothing ->
            ( model, Command.none )


busyBots : BackendModel -> Set String
busyBots model =
    SeqDict.values model.games
        |> List.concatMap (\game -> [ game.x.player, game.o.player ])
        |> List.filterMap
            (\key ->
                case key of
                    BotKey botId ->
                        Just botId

                    _ ->
                        Nothing
            )
        |> List.append (List.concatMap (\table -> [ table.x, table.o ]) model.tournament.tables)
        |> Set.fromList


{-| A free bot within 60 to 160 points of the player (wider when needed),
never the opponent of the player's previous game.
-}
pickBot : PlayerKey -> BackendModel -> ( Maybe String, BackendModel )
pickBot key model =
    let
        rating =
            (profileOf key model).rating.value

        busy =
            busyBots model

        lastOpponent =
            SeqDict.values model.finishedGames
                |> List.filter (\game -> game.x.player == key || game.o.player == key)
                |> List.sortBy (\game -> -(Effect.Time.posixToMillis game.startedAt))
                |> List.head
                |> Maybe.map
                    (\game ->
                        if game.x.player == key then
                            game.o.player

                        else
                            game.x.player
                    )

        blocked =
            blocksOf key model |> List.map .ref |> Set.fromList

        free =
            SeqDict.toList model.bots
                |> List.filter
                    (\( botId, _ ) ->
                        not (Set.member botId busy)
                            && (lastOpponent /= Just (BotKey botId))
                            && (Set.isEmpty blocked || not (Set.member (refOf (BotKey botId)) blocked))
                    )

        ( reach, model2 ) =
            roll (Random.float 60 160) model

        within distance =
            List.filter (\( _, bot ) -> abs (bot.profile.rating.value - rating) <= distance) free

        candidates =
            [ reach, 250, 400, 700, 5000 ]
                |> List.map within
                |> List.Extra.find (not << List.isEmpty)
                |> Maybe.withDefault []
    in
    case candidates of
        first :: rest ->
            let
                ( ( botId, _ ), model3 ) =
                    roll (Random.uniform first rest) model2
            in
            ( Just botId, model3 )

        [] ->
            ( Nothing, model2 )



-- BOTS


{-| The pool of bots, made once. Ratings spread from about 900 to 2100, each
with a style that matches its rating, a record and a last visit, so the
leaderboard looks like players' (they are indistinguishable from them).
-}
ensureBots : BackendModel -> BackendModel
ensureBots model =
    if SeqDict.size model.bots >= botPoolSize then
        model

    else
        let
            ( model2, _ ) =
                List.foldl
                    (\index ( m, _ ) ->
                        let
                            ( name, m2 ) =
                                freshPseudo m

                            ( ( bot, botId ), m3 ) =
                                roll (botGenerator name m.now) m2
                        in
                        ( { m3 | bots = SeqDict.insert botId bot m3.bots }, index )
                    )
                    ( model, 0 )
                    (List.range (SeqDict.size model.bots) (botPoolSize - 1))
        in
        model2


botGenerator : String -> Effect.Time.Posix -> Generator ( Bot, String )
botGenerator name now =
    Random.map5
        (\strength games deviation daysAgo idDigits ->
            let
                persona =
                    personaFor strength

                value =
                    900 + strength * 1200

                wins =
                    round (toFloat games * (0.25 + 0.45 * strength))

                draws =
                    round (toFloat games * 0.08)
            in
            ( { profile =
                    { name = name
                    , rating = { value = toFloat (round value), deviation = deviation, volatility = 0.06 }
                    , games = games
                    , wins = wins
                    , draws = draws
                    , losses = max 0 (games - wins - draws)
                    , xp = games * Levels.pastGame
                    , xpDay = 0
                    , curve = []
                    , lastSeen = Effect.Time.millisToPosix (Effect.Time.posixToMillis now - round (daysAgo * 24 * 3600 * 1000))
                    }
              , persona = persona
              }
            , "bot-" ++ idDigits
            )
        )
        (Random.float 0 1 |> Random.map (\x -> x ^ 1.3))
        (Random.int 6 400)
        (Random.float 55 95)
        (Random.float 0 6)
        (Random.list 12 (Random.int 0 9) |> Random.map (List.map String.fromInt >> String.concat))


{-| Strength 0..1 to a style: weak bots look 2 moves ahead and slip often,
strong ones 4 moves and rarely slip.
-}
personaFor : Float -> BotPersona
personaFor strength =
    if strength < 0.25 then
        { depth = 2, slip = 0.45 - strength, paceMinMs = 900, paceMaxMs = 3500 }

    else if strength < 0.5 then
        { depth = 2, slip = 0.3 - 0.4 * (strength - 0.25), paceMinMs = 1000, paceMaxMs = 4000 }

    else if strength < 0.75 then
        { depth = 3, slip = 0.15 - 0.4 * (strength - 0.5), paceMinMs = 1200, paceMaxMs = 4500 }

    else
        { depth = 4, slip = max 0.01 (0.08 - 0.28 * (strength - 0.75)), paceMinMs = 1500, paceMaxMs = 5000 }


difficultyFor : Int -> BotDifficulty
difficultyFor depth =
    if depth <= 2 then
        Easy

    else if depth == 3 then
        Medium

    else
        Hard


{-| When it is a bot's turn, its move comes after a human-like pause.
-}
scheduleBot : ServerGame -> BackendModel -> ( BackendModel, Cmd )
scheduleBot game model =
    case ( game.ending, (seatOf game.play.currentPlayer game).player ) of
        ( Nothing, BotKey botId ) ->
            case SeqDict.get botId model.bots of
                Just bot ->
                    let
                        moves =
                            List.length game.moveHistory

                        -- The first moves come quicker, then it slows down as the board fills
                        ( pace, model2 ) =
                            roll (Random.int bot.persona.paceMinMs bot.persona.paceMaxMs) model

                        delay =
                            if moves < 2 then
                                min pace 1800

                            else
                                pace
                    in
                    ( model2
                    , Effect.Process.sleep (Duration.milliseconds (toFloat delay))
                        |> Effect.Task.perform (\_ -> BotMoveDue game.id moves)
                    )

                Nothing ->
                    ( model, Command.none )

        _ ->
            ( model, Command.none )


botMoveDue : Id GameId -> Int -> BackendModel -> ( BackendModel, Cmd )
botMoveDue gameId moveCount model =
    case SeqDict.get gameId model.games of
        Just game ->
            case ( (seatOf game.play.currentPlayer game).player, List.length game.moveHistory == moveCount ) of
                ( BotKey botId, True ) ->
                    let
                        persona =
                            SeqDict.get botId model.bots |> Maybe.map .persona |> Maybe.withDefault (personaFor 0.5)

                        ( chosen, model2 ) =
                            botChoice persona game.play model
                    in
                    case chosen of
                        Just botMove ->
                            playMove game botMove False model2

                        Nothing ->
                            ( model2, Command.none )

                _ ->
                    ( model, Command.none )

        Nothing ->
            ( model, Command.none )


botChoice : BotPersona -> Play -> BackendModel -> ( Maybe Move, BackendModel )
botChoice persona play model =
    let
        legal =
            legalMoves play

        ( slipRoll, model2 ) =
            roll (Random.float 0 1) model
    in
    case legal of
        first :: rest ->
            if slipRoll < persona.slip then
                roll (Random.uniform first rest) model2 |> Tuple.mapFirst Just

            else
                let
                    -- Looking 4 moves ahead over the whole board takes seconds of the
                    -- server's single thread: the strongest bots look 3 ahead when free
                    depth =
                        if play.activeBoard == Nothing then
                            min 3 persona.depth

                        else
                            persona.depth
                in
                ( Bot.findBestMove play (difficultyFor depth), model2 )

        [] ->
            ( Nothing, model2 )


legalMoves : Play -> List Move
legalMoves play =
    GameLogic.getAllAvailableMoves play
        |> List.map (\( b, c ) -> { boardIndex = b, cellIndex = c })



-- GAMES


seatOf : PlayerSide -> ServerGame -> Seat
seatOf side game =
    case side of
        X ->
            game.x

        O ->
            game.o


sideOf : PlayerKey -> ServerGame -> PlayerSide
sideOf key game =
    if game.x.player == key then
        X

    else
        O


emptyPlay : Play
emptyPlay =
    { boards = List.repeat 9 GameLogic.emptySmallBoard
    , currentPlayer = X
    , winner = Nothing
    , gameResult = Nothing
    , activeBoard = Nothing
    , lastMove = Nothing
    }


startGame : Bool -> PlayerKey -> PlayerKey -> BackendModel -> ( BackendModel, Cmd )
startGame =
    startGameIn Nothing


{-| A tournament's game is rated like a ranked one, as on Lichess (and in Tamalou).
-}
startTournamentGame : Int -> PlayerKey -> PlayerKey -> BackendModel -> ( BackendModel, Cmd )
startTournamentGame number =
    startGameIn (Just { number = number, x = Nothing, o = Nothing }) True


startGameIn : Maybe TournamentGame -> Bool -> PlayerKey -> PlayerKey -> BackendModel -> ( BackendModel, Cmd )
startGameIn tournament rated a b model =
    let
        ( ( uuid, aIsX ), model2 ) =
            roll (Random.pair UUID.generator (Random.uniform True [ False ])) model

        ( xKey, oKey ) =
            if aIsX then
                ( a, b )

            else
                ( b, a )

        seat key =
            let
                profile =
                    profileOf key model2
            in
            { player = key, name = profile.name, ratingBefore = profile.rating, missedInARow = 0 }

        game =
            { id = Id uuid
            , x = seat xKey
            , o = seat oKey
            , play = emptyPlay
            , moveHistory = []
            , startedAt = model.now
            , turnDeadline = Effect.Time.millisToPosix (nowMs model + turnMs)
            , ending = Nothing
            , rated = rated
            , tournament = tournament
            }

        model3 =
            { model2 | games = SeqDict.insert game.id game model2.games }

        ( model4, botCmd ) =
            scheduleBot game model3
    in
    ( model4
    , Command.batch
        [ sendGameTo xKey game model4
        , sendGameTo oKey game model4
        , botCmd
        ]
    )


toFrontendGame : PlayerKey -> ServerGame -> FrontendOnlineGame
toFrontendGame key game =
    let
        side =
            sideOf key game

        ( mine, theirs ) =
            if side == X then
                ( game.x, game.o )

            else
                ( game.o, game.x )
    in
    { id = game.id
    , me = { name = mine.name, rating = mine.ratingBefore, ref = "" }
    , opponent = { name = theirs.name, rating = theirs.ratingBefore, ref = refOf theirs.player }
    , boards = game.play.boards
    , currentPlayer = game.play.currentPlayer
    , selfSide = side
    , activeBoard = game.play.activeBoard
    , lastMove = game.play.lastMove
    , moveHistory = game.moveHistory
    , currentMoveIndex = List.length game.moveHistory - 1
    , winner = game.play.winner
    , gameResult =
        game.ending
            |> Maybe.map (\ending -> resultFor side ending.winner)
    , turnDeadline = game.turnDeadline
    , serverNow = game.startedAt
    , opponentAway = False
    , rated = game.rated
    , replayable = False
    , tournament =
        game.tournament
            |> Maybe.map
                (\part ->
                    { number = part.number
                    , score =
                        if side == X then
                            part.x

                        else
                            part.o
                    }
                )
    , ending =
        game.ending
            |> Maybe.map
                (\ending ->
                    let
                        xp =
                            if side == X then
                                ending.xXp

                            else
                                ending.oXp
                    in
                    { result = resultFor side ending.winner
                    , reason = ending.reason
                    , xpGained = xp.gained
                    , xpTotal = xp.total
                    , ratingBefore = mine.ratingBefore
                    , ratingAfter =
                        if side == X then
                            ending.xAfter

                        else
                            ending.oAfter
                    }
                )
    }


resultFor : PlayerSide -> Maybe PlayerSide -> GameResult
resultFor side winner =
    case winner of
        Just w ->
            if w == side then
                Won

            else
                Lost

        Nothing ->
            Draw


sendGameTo : PlayerKey -> ServerGame -> BackendModel -> Cmd
sendGameTo key game model =
    sendTo key (gameMessage key game model) model


sendGameToClient : ClientId -> PlayerKey -> ServerGame -> BackendModel -> Cmd
sendGameToClient clientId key game model =
    Effect.Lamdera.sendToFrontend clientId (gameMessage key game model)


{-| A move or a forfeit on a game that is over: the player's screen missed the end, so send it again.
-}
resendEnding : PlayerKey -> Id GameId -> BackendModel -> Cmd
resendEnding key gameId model =
    case SeqDict.get gameId model.finishedGames of
        Just game ->
            if game.x.player == key || game.o.player == key then
                sendGameTo key game model

            else
                Command.none

        Nothing ->
            Command.none


gameMessage : PlayerKey -> ServerGame -> BackendModel -> ToFrontend
gameMessage key game model =
    let
        opponentKey =
            if game.x.player == key then
                game.o.player

            else
                game.x.player

        frontendGame =
            toFrontendGame key game
    in
    GameToFrontend
        { frontendGame
            | opponentAway = game.ending == Nothing && not (isOnline opponentKey model)
            , serverNow = model.now
            , replayable = game.ending /= Nothing && History.replayOf key game.id model.history /= Nothing
        }


{-| A move sent by a player: it must be their game, their turn, and legal.
-}
move : SessionId -> Id GameId -> Move -> BackendModel -> ( BackendModel, Cmd )
move sessionId gameId wanted model =
    let
        key =
            keyOf sessionId model
    in
    case SeqDict.get gameId model.games of
        Just game ->
            if (seatOf game.play.currentPlayer game).player /= key then
                -- Not your turn (or not your game): resend the truth
                ( model, sendGameTo key game model )

            else if GameLogic.isValidMove game.play wanted.boardIndex wanted.cellIndex then
                playMove game wanted False model

            else
                ( model, sendGameTo key game model )

        Nothing ->
            ( model, resendEnding key gameId model )


{-| Plays a legal move for the side to move. `forced` is the server playing
for a player whose time ran out.
-}
playMove : ServerGame -> Move -> Bool -> BackendModel -> ( BackendModel, Cmd )
playMove game chosen forced model =
    let
        side =
            game.play.currentPlayer

        play =
            GameLogic.makeMove game.play chosen side

        updateSeat seat =
            { seat
                | missedInARow =
                    if forced then
                        seat.missedInARow + 1

                    else
                        0
            }

        game2 =
            { game
                | play = play
                , moveHistory = game.moveHistory ++ [ chosen ]
                , turnDeadline = Effect.Time.millisToPosix (nowMs model + turnMs)
                , x =
                    if side == X then
                        updateSeat game.x

                    else
                        game.x
                , o =
                    if side == O then
                        updateSeat game.o

                    else
                        game.o
            }
    in
    if play.winner /= Nothing || GameLogic.isBigBoardComplete play.boards then
        finish game2 play.winner ByBoard model

    else
        let
            model2 =
                { model | games = SeqDict.insert game2.id game2 model.games }

            ( model3, botCmd ) =
                scheduleBot game2 model2

            next =
                seatOf play.currentPlayer game2

            -- The player whose turn it is left the app (closed, or in the background): a notification
            turnPush =
                case next.player of
                    BotKey _ ->
                        Command.none

                    key ->
                        if isOnline key model3 then
                            Command.none

                        else
                            Push.sendToSessions (sessionsOf key model3)
                                (Push.turnNote (gameKey game2) (seatOf side game2).name)
                                model3
        in
        ( model3
        , Command.batch
            [ sendGameTo game2.x.player game2 model3
            , sendGameTo game2.o.player game2 model3
            , botCmd
            , turnPush
            ]
        )


gameKey : ServerGame -> String
gameKey game =
    case game.id of
        Id uuid ->
            UUID.toString uuid


abandon : SessionId -> Id GameId -> BackendModel -> ( BackendModel, Cmd )
abandon sessionId gameId model =
    let
        key =
            keyOf sessionId model
    in
    case SeqDict.get gameId model.games of
        Just game ->
            if game.x.player == key || game.o.player == key then
                let
                    loser =
                        sideOf key game
                in
                if List.length game.moveHistory < abortBefore then
                    finish game Nothing ByAbort model

                else
                    finish game (Just (GameLogic.nextPlayer loser)) ByForfeit model

            else
                ( model, Command.none )

        Nothing ->
            ( model, resendEnding key gameId model )


{-| Leaving a game before this many moves aborts it (as on Lichess, before both
sides have really played): a misclick on Play costs nothing, and neither does
the hourly sentinel's game.
-}
abortBefore : Int
abortBefore =
    4


{-| The game is over: both ratings move (Glicko-2, from the ratings at the
start), records are counted, and both players get the ending. An aborted game
changes neither.
-}
finish : ServerGame -> Maybe PlayerSide -> EndReason -> BackendModel -> ( BackendModel, Cmd )
finish game winner reason model =
    let
        rated =
            reason /= ByAbort && game.rated

        xScore =
            case winner of
                Just X ->
                    1

                Just O ->
                    0

                Nothing ->
                    0.5

        ( xAfter, oAfter ) =
            if rated then
                Rating.updatePair game.x.ratingBefore game.o.ratingBefore xScore

            else
                ( game.x.ratingBefore, game.o.ratingBefore )

        -- Everyone who played to the end gains some: not a player who left or let their clock run out
        withXp side profile =
            let
                result =
                    resultFor side winner
            in
            if reason == ByAbort || (reason /= ByBoard && result == Lost) then
                profile

            else
                { profile
                    | xp =
                        profile.xp
                            + Levels.gain
                                { result = result
                                , smallBoards = List.Extra.count (\board -> board.winner == Just side) game.play.boards
                                , firstToday = profile.xpDay /= today
                                }
                    , xpDay = today
                }

        today =
            Levels.day (nowMs model)

        xpGain key =
            let
                total =
                    (profileOf key model2).xp
            in
            { gained = total - (profileOf key model).xp, total = total }

        record side before after profile =
            if not rated then
                { profile | lastSeen = model.now }

            else
                { profile
                    | rating = after
                    , games = profile.games + 1
                    , wins =
                        profile.wins
                            + (if winner == Just side then
                                1

                               else
                                0
                              )
                    , losses =
                        profile.losses
                            + (if winner == Just (GameLogic.nextPlayer side) then
                                1

                               else
                                0
                              )
                    , draws =
                        profile.draws
                            + (if winner == Nothing then
                                1

                               else
                                0
                              )
                    , lastSeen = model.now
                    , curve =
                        Curve.add
                            { startedAt = Effect.Time.posixToMillis game.startedAt
                            , endedAt = nowMs model
                            , before = before.value
                            , after = after.value
                            }
                            profile.curve
                }

        -- A tournament's game goes to its standings
        ( tournamentGame, tournament ) =
            Tournament.Rules.finished (nowMs model) winner reason game model.tournament

        ended =
            { game | tournament = tournamentGame, ending = Just { winner = winner, reason = reason, xAfter = xAfter, oAfter = oAfter, at = model.now, xXp = xpGain game.x.player, oXp = xpGain game.o.player } }

        model2 =
            model
                |> setProfile game.x.player (record X game.x.ratingBefore xAfter (profileOf game.x.player model) |> withXp X)
                |> setProfile game.o.player (record O game.o.ratingBefore oAfter (profileOf game.o.player model) |> withXp O)

        model3 =
            { model2
                | games = SeqDict.remove game.id model2.games
                , finishedGames = SeqDict.insert game.id ended model2.finishedGames
                , history = History.keep ended model2.history
                , tournament = tournament
            }
    in
    ( model3
    , Command.batch
        [ sendGameTo game.x.player ended model3
        , sendGameTo game.o.player ended model3
        , notifyProfile game.x.player model3
        , notifyProfile game.o.player model3
        ]
    )



-- TICK


tick : Effect.Time.Posix -> BackendModel -> ( BackendModel, Cmd )
tick now model0 =
    let
        model =
            ensureBots { model0 | now = now }

        ( model2, matchCmd ) =
            matchmake model

        ( model3, botCmd ) =
            fillWithBots model2

        ( model4, timerCmd ) =
            runTimers model3

        ( model5, reminderCmd ) =
            reminders model4
    in
    ( prune model5 |> pruneChallenges, Command.batch [ matchCmd, botCmd, timerCmd, reminderCmd ] )


{-| Once a minute: a player away 3, 7 then 14 days gets one reminder each time,
at the hour (UTC) of their last visit, on the phones that allowed notifications.
Coming back starts over (Push.forgetVisit).
-}
reminders : BackendModel -> ( BackendModel, Cmd )
reminders model =
    if modBy 60000 (nowMs model) >= 1000 then
        ( model, Command.none )

    else
        let
            day =
                24 * 3600 * 1000

            players =
                SeqDict.keys model.pushDevices
                    |> List.map (\sessionId -> keyOf sessionId model)
                    |> List.foldr
                        (\key acc ->
                            if List.member key acc then
                                acc

                            else
                                key :: acc
                        )
                        []

            due key =
                let
                    profile =
                        profileOf key model

                    away =
                        nowMs model - Effect.Time.posixToMillis profile.lastSeen

                    step =
                        if away >= 14 * day then
                            3

                        else if away >= 7 * day then
                            2

                        else if away >= 3 * day then
                            1

                        else
                            0

                    sent =
                        SeqDict.get key model.remindersSent |> Maybe.withDefault 0
                in
                if
                    (step > sent)
                        && (Effect.Time.toHour Effect.Time.utc model.now == Effect.Time.toHour Effect.Time.utc profile.lastSeen)
                        && not (isOnline key model)
                then
                    Just ( key, step, profile )

                else
                    Nothing
        in
        List.filterMap due players
            |> List.foldl
                (\( key, step, profile ) ( m, cmds ) ->
                    ( { m | remindersSent = SeqDict.insert key step m.remindersSent }
                    , Push.sendToSessions (sessionsOf key m) (Push.reminderNote step profile) m :: cmds
                    )
                )
                ( model, [] )
            |> Tuple.mapSecond Command.batch


runTimers : BackendModel -> ( BackendModel, Cmd )
runTimers model =
    SeqDict.values model.games
        |> List.filter (\game -> Effect.Time.posixToMillis game.turnDeadline <= nowMs model)
        |> List.foldl
            (\game ( m, cmds ) ->
                case SeqDict.get game.id m.games of
                    Just live ->
                        let
                            ( m2, cmd ) =
                                timeOut live m
                        in
                        ( m2, cmd :: cmds )

                    Nothing ->
                        ( m, cmds )
            )
            ( model, [] )
        |> Tuple.mapSecond Command.batch


timeOut : ServerGame -> BackendModel -> ( BackendModel, Cmd )
timeOut game model =
    let
        side =
            game.play.currentPlayer

        seat =
            seatOf side game
    in
    case seat.player of
        BotKey _ ->
            -- A bot never runs out of time. Its move was lost (a deploy drops the sleeping ones): schedule it again
            let
                game2 =
                    { game | turnDeadline = Effect.Time.millisToPosix (nowMs model + turnMs) }

                ( model2, botCmd ) =
                    scheduleBot game2 { model | games = SeqDict.insert game.id game2 model.games }
            in
            ( model2
            , Command.batch [ sendGameTo game2.x.player game2 model2, sendGameTo game2.o.player game2 model2, botCmd ]
            )

        _ ->
            if seat.missedInARow >= 1 || not (isOnline seat.player model) then
                finish game (Just (GameLogic.nextPlayer side)) ByTimeout model

            else
                let
                    ( chosen, model2 ) =
                        botChoice (personaFor 0.1) game.play model
                in
                case chosen of
                    Just forcedMove ->
                        playMove game forcedMove True model2

                    Nothing ->
                        finish game game.play.winner ByBoard model2


prune : BackendModel -> BackendModel
prune model =
    let
        now =
            nowMs model

        recentGame game =
            case game.ending of
                Just ending ->
                    now - Effect.Time.posixToMillis ending.at < keepFinishedMs

                Nothing ->
                    True

        -- A guest who never played and hasn't come back for 30 days is forgotten
        keepGuest sessionId profile =
            profile.games > 0 || SeqDict.member sessionId model.connections || now - Effect.Time.posixToMillis profile.lastSeen < 30 * 24 * 3600 * 1000
    in
    { model
        | finishedGames = SeqDict.filter (\_ game -> recentGame game) model.finishedGames
        , guests = SeqDict.filter keepGuest model.guests
    }



-- LEADERBOARD


{-| Everybody seen within the week with enough games for a settled rating,
best first.
-}
leaderboardEntries : BackendModel -> List ( PlayerKey, PlayerProfile )
leaderboardEntries model =
    let
        recent profile =
            nowMs model - Effect.Time.posixToMillis profile.lastSeen < leaderboardWindowMs
    in
    (List.map (\( id, account ) -> ( AccountKey id, account.profile )) (SeqDict.toList model.accounts)
        ++ List.map (\( id, profile ) -> ( GuestKey id, profile )) (SeqDict.toList model.guests)
        ++ List.map (\( id, bot ) -> ( BotKey id, bot.profile )) (SeqDict.toList model.bots)
    )
        |> List.filter (\( _, profile ) -> Rating.isLeaderboardEligible profile.games profile.rating && recent profile)
        |> List.sortBy (\( _, profile ) -> -profile.rating.value)


{-| The top 100 of players seen in the last 7 days with a settled rating (or
5 games), and my own row wherever I stand. Each row but mine carries the
player's reference, for their card.
-}
leaderboard : SessionId -> BackendModel -> Leaderboard
leaderboard sessionId model =
    let
        me =
            keyOf sessionId model

        rows =
            List.indexedMap
                (\index ( key, profile ) ->
                    ( key
                    , { rank = index + 1
                      , name = profile.name
                      , rating = profile.rating
                      , games = profile.games
                      , isMe = key == me
                      , ref = ""
                      }
                    )
                )
                (leaderboardEntries model)

        withRef ( key, row ) =
            if row.isMe then
                row

            else
                { row | ref = refOf key }
    in
    { top = List.filter (\( _, row ) -> row.rank <= 100) rows |> List.map withRef
    , me = List.Extra.find (Tuple.second >> .isMe) rows |> Maybe.map Tuple.second
    }



-- REPORT AND BLOCK (App Store guideline 1.2, as in Tamalou)


blocksOf : PlayerKey -> BackendModel -> List BlockedPlayer
blocksOf key model =
    SeqDict.get key model.blocks |> Maybe.withDefault []


eitherBlocked : PlayerKey -> PlayerKey -> BackendModel -> Bool
eitherBlocked a b model =
    let
        blocks who other =
            case SeqDict.get who model.blocks of
                Just list ->
                    List.any (\blocked -> blocked.ref == refOf other) list

                Nothing ->
                    False
    in
    blocks a b || blocks b a


{-| The player a reference names, among those the app can show: the opponents
of my games (live and of the last day), the tournament and the leaderboard.
-}
resolveRef : PlayerKey -> String -> BackendModel -> Maybe PlayerKey
resolveRef me ref model =
    let
        opponents =
            (SeqDict.values model.games ++ SeqDict.values model.finishedGames)
                |> List.filterMap
                    (\game ->
                        if game.x.player == me then
                            Just game.o.player

                        else if game.o.player == me then
                            Just game.x.player

                        else
                            Nothing
                    )
    in
    (opponents ++ Tournament.Rules.players model.tournament ++ List.map Tuple.first (leaderboardEntries model))
        |> List.Extra.find (\key -> key /= me && refOf key == ref)


{-| A report is kept, and goes to the developer through the notification relay
(push/ keeps it until the PC's sentinel relays it to Telegram).
-}
report : SessionId -> String -> ReportReason -> BackendModel -> ( BackendModel, Cmd )
report sessionId ref reason model =
    let
        me =
            keyOf sessionId model
    in
    case resolveRef me ref model of
        Just target ->
            let
                entry =
                    { from = me
                    , fromName = (profileOf me model).name
                    , target = target
                    , name = (profileOf target model).name
                    , reason = reason
                    , at = model.now
                    }
            in
            ( { model | reports = List.take 500 (entry :: model.reports) }, Push.relayReport entry )

        Nothing ->
            ( model, Command.none )


{-| Block (True) or unblock (False): a blocked player is never paired with me
again by the ladder (Tamalou: "never seated with you again"). Unblocking only
needs the reference, from my own list.
-}
block : SessionId -> String -> Bool -> BackendModel -> ( BackendModel, Cmd )
block sessionId ref on model =
    let
        me =
            keyOf sessionId model

        mine =
            blocksOf me model

        model2 =
            if on then
                case resolveRef me ref model of
                    Just target ->
                        if List.any (\b -> b.ref == ref) mine then
                            model

                        else
                            { model
                                | blocks = SeqDict.insert me (List.take 200 ({ ref = ref, name = (profileOf target model).name } :: mine)) model.blocks

                                -- Neither follows the other any more
                                , follows =
                                    model.follows
                                        |> SeqDict.update me (Maybe.map (List.filter ((/=) target)))
                                        |> SeqDict.update target (Maybe.map (List.filter ((/=) me)))
                            }

                    Nothing ->
                        model

            else
                case List.filter (\b -> b.ref /= ref) mine of
                    [] ->
                        { model | blocks = SeqDict.remove me model.blocks }

                    rest ->
                        { model | blocks = SeqDict.insert me rest model.blocks }
    in
    ( model2, notifyProfile me model2 )



-- CHALLENGES


challengeTtlMs : Int
challengeTtlMs =
    24 * 3600 * 1000


myChallenge : PlayerKey -> BackendModel -> Maybe ( String, Challenge )
myChallenge key model =
    -- An invitation has no link to share
    SeqDict.toList model.challenges |> List.Extra.find (\( _, challenge ) -> challenge.from == key && challenge.to == Nothing)


{-| The challenge a friend accepted while its author was away, if that friend is still here and free. -}
waitingChallenge : PlayerKey -> BackendModel -> Maybe ( String, Challenge, PlayerKey )
waitingChallenge key model =
    case myChallenge key model of
        Just ( code, challenge ) ->
            case challenge.accepter of
                Just accepter ->
                    if isOnline accepter model && not (inLiveGame accepter model) && not (inLiveGame key model) then
                        Just ( code, challenge, accepter )

                    else
                        Nothing

                Nothing ->
                    Nothing

        Nothing ->
            Nothing


codeGenerator : Generator String
codeGenerator =
    Random.list 6 (Random.uniform 'A' (String.toList "BCDEFGHJKMNPQRSTUVWXYZ23456789"))
        |> Random.map String.fromList


{-| "Challenge a friend": the player's link, the same one until it is used or cancelled. -}
createChallenge : SessionId -> BackendModel -> ( BackendModel, Cmd )
createChallenge sessionId model0 =
    let
        model =
            ensureGuest sessionId model0

        key =
            keyOf sessionId model
    in
    case myChallenge key model of
        Just ( code, _ ) ->
            ( model, sendTo key (ChallengeToFrontend (MyChallenge code)) model )

        Nothing ->
            let
                ( code, model2 ) =
                    roll codeGenerator model

                model3 =
                    { model2
                        | challenges =
                            SeqDict.insert code
                                { from = key, fromName = (profileOf key model2).name, createdAt = model2.now, accepter = Nothing, to = Nothing }
                                model2.challenges
                    }
            in
            if SeqDict.member code model.challenges then
                createChallenge sessionId model2

            else
                ( model3, sendTo key (ChallengeToFrontend (MyChallenge code)) model3 )


cancelChallenge : SessionId -> BackendModel -> ( BackendModel, Cmd )
cancelChallenge sessionId model =
    let
        key =
            keyOf sessionId model

        ( mine, others ) =
            SeqDict.partition (\_ challenge -> challenge.from == key) model.challenges

        model2 =
            { model | challenges = others }

        -- Whoever was waiting for me, or was looking at my invitation
        told challenge =
            List.filterMap identity [ challenge.accepter, challenge.to ]
                |> List.map (\player -> sendTo player (ChallengeToFrontend (ChallengeGone ChallengeExpired)) model2)
    in
    ( model2
    , Command.batch (sendTo key (ChallengeToFrontend NoChallenge) model2 :: List.concatMap told (SeqDict.values mine))
    )


{-| A friend opened the link /d/CODE. -}
acceptChallenge : SessionId -> String -> BackendModel -> ( BackendModel, Cmd )
acceptChallenge sessionId rawCode model0 =
    let
        model =
            ensureGuest sessionId model0

        key =
            keyOf sessionId model

        code =
            String.toUpper (String.trim rawCode)

        reply view =
            sendTo key (ChallengeToFrontend view) model
    in
    case SeqDict.get code model.challenges of
        Nothing ->
            ( model, reply (ChallengeGone ChallengeExpired) )

        Just challenge ->
            if challenge.from == key then
                ( model, reply (MyChallenge code) )

            else if challenge.to /= Nothing && challenge.to /= Just key then
                -- An invitation meant for someone else
                ( model, reply (ChallengeGone ChallengeExpired) )

            else if inLiveGame key model then
                -- Already playing: the frontend shows that game (connected sends it)
                ( model, reply NoChallenge )

            else if inLiveGame challenge.from model then
                ( model, reply (ChallengeGone ChallengeBusy) )

            else if isOnline challenge.from model then
                startChallenge code challenge key model

            else
                let
                    model2 =
                        { model | challenges = SeqDict.insert code { challenge | accepter = Just key } model.challenges }
                in
                ( model2
                , Command.batch
                    [ sendTo key (ChallengeToFrontend (WaitingFor challenge.fromName)) model2
                    , Push.sendToSessions (sessionsOf challenge.from model2)
                        (Push.challengeNote (profileOf key model2).name)
                        model2
                    ]
                )


startChallenge : String -> Challenge -> PlayerKey -> BackendModel -> ( BackendModel, Cmd )
startChallenge code challenge accepter model =
    let
        model2 =
            { model
                | challenges = SeqDict.remove code model.challenges
                , queue = List.filter (\entry -> entry.player /= challenge.from && entry.player /= accepter) model.queue
            }

        ( model3, cmd ) =
            startGame False challenge.from accepter model2
    in
    ( model3
    , Command.batch
        [ cmd
        , sendTo challenge.from (ChallengeToFrontend NoChallenge) model3
        , sendTo accepter (ChallengeToFrontend NoChallenge) model3
        , sendTo challenge.from (MatchmakingToFrontend False) model3
        , sendTo accepter (MatchmakingToFrontend False) model3
        ]
    )


{-| Links expire after a day; a friend who left stops waiting. -}
pruneChallenges : BackendModel -> BackendModel
pruneChallenges model =
    { model
        | challenges =
            model.challenges
                |> SeqDict.filter (\_ challenge -> nowMs model - Effect.Time.posixToMillis challenge.createdAt < challengeTtlMs)
                |> SeqDict.map
                    (\_ challenge ->
                        case challenge.accepter of
                            Just accepter ->
                                if isOnline accepter model then
                                    challenge

                                else
                                    { challenge | accepter = Nothing }

                            Nothing ->
                                challenge
                    )
    }
