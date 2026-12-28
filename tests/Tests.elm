module Tests exposing (suite)

import Accounts
import Achievements
import Admins
import AppVersions
import Backend
import Bot
import Crypto.Hash
import Curve
import Dict
import Effect.Browser.Dom as Dom
import Effect.Command exposing (BackendOnly, Command)
import Effect.Http exposing (Response(..))
import Effect.Lamdera exposing (SessionId)
import Effect.Test exposing (FileUpload(..), HttpResponse(..), MultipleFilesUpload(..))
import Effect.Time
import Feedback
import Expect
import Friends
import Frontend
import GameLogic
import History
import History.View as HistoryView
import I18n exposing (Language(..))
import Id exposing (Id(..))
import Json.Encode
import Ladder
import LamderaRPC
import Levels
import Names
import Push
import RPC
import Rating
import SeqDict
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import Time
import Tournament
import Tournament.Rules as Rules
import Types exposing (..)
import UUID
import Url


suite : Test
suite =
    describe "Ultimate Morpion"
        [ describe "Rules" ruleTests
        , describe "Rating" ratingTests
        , describe "Names" nameTests
        , describe "Ladder" ladderTests
        , describe "Accounts" accountTests
        , describe "Report and block" safetyTests
        , describe "Notifications" pushTests
        , describe "Friend challenges" challengeTests
        , describe "Feedback and admins" feedbackTests
        , describe "Sign in with Apple" appleTests
        , describe "App updates" updateTests
        , describe "My games and replay" historyTests
        , describe "Game Center" achievementTests
        , describe "Experience and levels" levelTests
        , describe "Friends" friendTests
        , describe "Player card and rating curve" playerTests
        , describe "Tournament" tournamentTests
        , describe "Called from outside" outsideTests
        , describe "End to end" (List.map Effect.Test.toTest endToEndTests)
        ]



-- CALLED FROM OUTSIDE (RPC.elm)


outsideTests : List Test
outsideTests =
    let
        ask endpoint model =
            RPC.lamdera_handleEndpoints Json.Encode.null { sessionId = "s", endpoint = endpoint, requestId = "r", headers = Dict.empty, body = LamderaRPC.BodyString "" } model
                |> (\( result, after, _ ) -> ( result, after == model ))
    in
    [ test "the relay hears when the server last ticked, and nothing changes" <|
        \_ ->
            case ask "awake" (at 1000000 freshBackend) of
                ( LamderaRPC.ResultJson answer, True ) ->
                    Json.Encode.encode 0 answer |> String.contains ("\"tickedAt\":" ++ String.fromInt (t0 + 1000000)) |> Expect.equal True

                _ ->
                    Expect.fail "expected JSON and the same model"
    , test "nothing else answers" <|
        \_ ->
            case ask "accounts" freshBackend of
                ( LamderaRPC.ResultRaw 404 _ _ _, True ) ->
                    Expect.pass

                _ ->
                    Expect.fail "expected a 404"
    ]



-- RULES


ruleTests : List Test
ruleTests =
    let
        afterCentre =
            GameLogic.makeMove emptyPlay { boardIndex = 4, cellIndex = 0 } X
    in
    [ test "the move after cell 0 must go to board 0" <|
        \_ ->
            ( GameLogic.isValidMove afterCentre 0 4, GameLogic.isValidMove afterCentre 5 4 )
                |> Expect.equal ( True, False )
    , test "a filled cell can't be played again" <|
        \_ ->
            GameLogic.isValidMove (GameLogic.makeMove emptyPlay { boardIndex = 0, cellIndex = 0 } X) 0 0
                |> Expect.equal False
    , test "the bot has no move once the game is won, nor on a full board" <|
        \_ ->
            let
                won =
                    { emptyPlay | winner = Just X }

                fullBoard =
                    { cells = List.map Filled [ X, O, X, X, O, O, O, X, X ], winner = Nothing }

                draw =
                    { emptyPlay | boards = List.repeat 9 fullBoard }
            in
            List.concatMap (\play -> List.map (Bot.findBestMove play) [ Easy, Medium, Hard, Elite ]) [ won, draw ]
                |> Expect.equal (List.repeat 8 Nothing)
    , test "the bot still moves when a single cell is left" <|
        \_ ->
            let
                fullBoard =
                    { cells = List.map Filled [ X, O, X, X, O, O, O, X, X ], winner = Nothing }

                lastCell =
                    { emptyPlay
                        | boards = List.repeat 8 fullBoard ++ [ { fullBoard | cells = Empty :: List.drop 1 fullBoard.cells } ]
                    }
            in
            List.map (Bot.findBestMove lastCell) [ Easy, Medium, Hard, Elite ]
                |> Expect.equal (List.repeat 4 (Just { boardIndex = 8, cellIndex = 0 }))
    ]



-- RATING


ratingTests : List Test
ratingTests =
    [ test "a newcomer is 1500? and unranked" <|
        \_ ->
            ( Rating.label Rating.initial, Rating.tierFor Rating.initial )
                |> Expect.equal ( "1500?", Rating.Unranked )
    , test "a first win moves a newcomer by about a hundred points" <|
        \_ ->
            let
                ( winner, loser ) =
                    Rating.updatePair Rating.initial Rating.initial 1
            in
            Expect.all
                [ \_ -> Expect.greaterThan 1600 winner.value
                , \_ -> Expect.lessThan 1400 loser.value
                , \_ -> Expect.lessThan 350 winner.deviation
                ]
                ()
    , test "a draw between equals keeps the value" <|
        \_ ->
            Rating.updatePair Rating.initial Rating.initial 0.5
                |> Tuple.first
                |> .value
                |> round
                |> Expect.equal 1500
    ]



-- NAMES


nameTests : List Test
nameTests =
    [ test "ordinary pseudos are accepted" <|
        \_ ->
            List.map Names.isAcceptable [ "Léa", "max_75", "NightOwl", "บีม", "Tom B." ]
                |> Expect.equal [ True, True, True, True, True ]
    , test "too short, too long, odd characters and machine words are refused" <|
        \_ ->
            List.map Names.isAcceptable [ "ab", "abcdefghijklmnopq", "<script>", "MorpionBot", "admin42", "123" ]
                |> Expect.equal [ False, False, False, False, False, False ]
    ]



-- LADDER (pure backend functions)


t0 : Int
t0 =
    1764800000000


at : Int -> BackendModel -> BackendModel
at ms model =
    { model | now = Effect.Time.millisToPosix (t0 + ms) }


freshBackend : BackendModel
freshBackend =
    Tuple.first Backend.init |> at 0


s0 : SessionId
s0 =
    Effect.Lamdera.sessionIdFromString "session0"


s1 : SessionId
s1 =
    Effect.Lamdera.sessionIdFromString "session1"


c0 : Effect.Lamdera.ClientId
c0 =
    Effect.Lamdera.clientIdFromString "client0"


c1 : Effect.Lamdera.ClientId
c1 =
    Effect.Lamdera.clientIdFromString "client1"


emptyPlay : Play
emptyPlay =
    { boards = List.repeat 9 GameLogic.emptySmallBoard
    , currentPlayer = X
    , winner = Nothing
    , gameResult = Nothing
    , activeBoard = Nothing
    , lastMove = Nothing
    }


drop : ( BackendModel, Command BackendOnly ToFrontend BackendMsg ) -> BackendModel
drop =
    Tuple.first


twoConnected : BackendModel
twoConnected =
    freshBackend
        |> Ladder.connected s0 c0
        |> drop
        |> Ladder.connected s1 c1
        |> drop


twoInAGame : BackendModel
twoInAGame =
    twoConnected
        |> Ladder.join s0
        |> drop
        |> Ladder.join s1
        |> drop


theGame : BackendModel -> Maybe ServerGame
theGame model =
    SeqDict.values model.games |> List.head


sessionToMove : ServerGame -> SessionId
sessionToMove game =
    let
        seat =
            if game.play.currentPlayer == X then
                game.x

            else
                game.o
    in
    if seat.player == GuestKey s0 then
        s0

    else
        s1


firstLegal : ServerGame -> Maybe Move
firstLegal game =
    GameLogic.getAllAvailableMoves game.play
        |> List.head
        |> Maybe.map (\( b, c ) -> { boardIndex = b, cellIndex = c })


{-| Every move of a game where both sides play their first legal move, and where it ends.
-}
friendGame : ( List Move, Play )
friendGame =
    let
        go moves play =
            case ( play.winner, GameLogic.getAllAvailableMoves play ) of
                ( Nothing, ( boardIndex, cellIndex ) :: _ ) ->
                    let
                        next =
                            { boardIndex = boardIndex, cellIndex = cellIndex }
                    in
                    go (next :: moves) (GameLogic.makeMove play next play.currentPlayer)

                _ ->
                    ( List.reverse moves, play )
    in
    go [] emptyPlay


{-| Both humans play their first legal move until the game ends.
-}
playOut : Int -> BackendModel -> BackendModel
playOut guard model =
    case ( theGame model, guard ) of
        ( Just game, n ) ->
            if n > 81 then
                model

            else
                case firstLegal game of
                    Just next ->
                        playOut (n + 1) (drop (Ladder.move (sessionToMove game) game.id next (at (n * 1000) model)))

                    Nothing ->
                        model

        ( Nothing, _ ) ->
            model


ladderTests : List Test
ladderTests =
    [ test "every connected device gets a guest with a pseudo and 1500?" <|
        \_ ->
            Ladder.myProfile s0 twoConnected
                |> (\me -> ( me.name /= "", Rating.label me.rating, me.signedIn ))
                |> Expect.equal ( True, "1500?", False )
    , test "two guests in the queue start a game together" <|
        \_ ->
            twoInAGame
                |> (\model -> ( SeqDict.size model.games, List.length model.queue ))
                |> Expect.equal ( 1, 0 )
    , test "a move out of turn is refused" <|
        \_ ->
            case theGame twoInAGame of
                Just game ->
                    let
                        wrong =
                            if sessionToMove game == s0 then
                                s1

                            else
                                s0
                    in
                    Ladder.move wrong game.id { boardIndex = 4, cellIndex = 4 } twoInAGame
                        |> drop
                        |> theGame
                        |> Maybe.map (.moveHistory >> List.length)
                        |> Expect.equal (Just 0)

                Nothing ->
                    Expect.fail "no game"
    , test "an illegal move is refused" <|
        \_ ->
            case theGame twoInAGame of
                Just game ->
                    let
                        afterFirst =
                            Ladder.move (sessionToMove game) game.id { boardIndex = 4, cellIndex = 0 } twoInAGame |> drop
                    in
                    case theGame afterFirst of
                        Just game2 ->
                            -- Must play in board 0
                            Ladder.move (sessionToMove game2) game2.id { boardIndex = 5, cellIndex = 0 } afterFirst
                                |> drop
                                |> theGame
                                |> Maybe.map (.moveHistory >> List.length)
                                |> Expect.equal (Just 1)

                        Nothing ->
                            Expect.fail "game vanished"

                Nothing ->
                    Expect.fail "no game"
    , test "a played-out game ends and both records and ratings move" <|
        \_ ->
            let
                done =
                    playOut 0 twoInAGame

                p0 =
                    Ladder.myProfile s0 done

                p1 =
                    Ladder.myProfile s1 done
            in
            Expect.all
                [ \_ -> Expect.equal 0 (SeqDict.size done.games)
                , \_ -> Expect.equal 1 (SeqDict.size done.finishedGames)
                , \_ -> Expect.equal ( 1, 1 ) ( p0.games, p1.games )
                , \_ -> Expect.lessThan 350 p0.rating.deviation
                , \_ -> Expect.equal 1 (p0.wins + p1.wins + p0.draws)
                ]
                ()
    , test "alone in the queue, a bot takes the seat within 11 seconds" <|
        \_ ->
            let
                model =
                    twoConnected
                        |> Ladder.tick (Effect.Time.millisToPosix t0)
                        |> drop
                        |> Ladder.join s0
                        |> drop
                        |> (\m -> Ladder.tick (Effect.Time.millisToPosix (t0 + 11500)) m)
                        |> drop
            in
            case theGame model of
                Just game ->
                    ( List.member (GuestKey s0) [ game.x.player, game.o.player ]
                    , List.any isBot [ game.x.player, game.o.player ]
                    )
                        |> Expect.equal ( True, True )

                Nothing ->
                    Expect.fail "no bot game"
    , test "a turn not played in time is played by the server, a second one loses" <|
        \_ ->
            case theGame twoInAGame of
                Just game ->
                    let
                        first =
                            Ladder.tick (Effect.Time.millisToPosix (t0 + 31000)) twoInAGame |> drop

                        second =
                            Ladder.tick (Effect.Time.millisToPosix (t0 + 62000)) first |> drop

                        third =
                            Ladder.tick (Effect.Time.millisToPosix (t0 + 93000)) second |> drop
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Just 1) (theGame first |> Maybe.map (.moveHistory >> List.length))
                        , \_ -> Expect.equal (Just 2) (theGame second |> Maybe.map (.moveHistory >> List.length))
                        , \_ ->
                            SeqDict.get game.id third.finishedGames
                                |> Maybe.andThen .ending
                                |> Maybe.map (\ending -> ( ending.reason, ending.winner ))
                                |> Expect.equal (Just ( ByTimeout, Just O ))
                        ]
                        ()

                Nothing ->
                    Expect.fail "no game"
    , test "abandoning before the 4th move aborts the game: no rating change, not counted" <|
        \_ ->
            case theGame twoInAGame of
                Just game ->
                    let
                        after =
                            Ladder.abandon s0 game.id twoInAGame |> drop

                        me =
                            Ladder.myProfile s0 after
                    in
                    ( SeqDict.get game.id after.finishedGames |> Maybe.andThen .ending |> Maybe.map (\ending -> ( ending.reason, ending.winner ))
                    , ( me.games, me.rating == Rating.initial )
                    )
                        |> Expect.equal ( Just ( ByAbort, Nothing ), ( 0, True ) )

                Nothing ->
                    Expect.fail "no game"
    , test "abandoning later gives the game to the opponent" <|
        \_ ->
            case theGame (playOut 78 twoInAGame) of
                Just game ->
                    Ladder.abandon s0 game.id (playOut 78 twoInAGame)
                        |> drop
                        |> (\model -> SeqDict.get game.id model.finishedGames)
                        |> Maybe.andThen .ending
                        |> Maybe.map (\ending -> ( ending.reason, ending.winner == Just (sideOfS0 game) ))
                        |> Expect.equal (Just ( ByForfeit, False ))

                Nothing ->
                    Expect.fail "no game"
    , test "the leaderboard lists settled players and bots, best first" <|
        \_ ->
            let
                board =
                    Ladder.tick (Effect.Time.millisToPosix t0) twoConnected
                        |> drop
                        |> Ladder.leaderboard s0

                values =
                    List.map (.rating >> .value) board.top
            in
            ( List.length board.top > 10, values == List.reverse (List.sort values), board.me )
                |> Expect.equal ( True, True, Nothing )
    ]


isBot : PlayerKey -> Bool
isBot key =
    case key of
        BotKey _ ->
            True

        _ ->
            False


sideOfS0 : ServerGame -> PlayerSide
sideOfS0 game =
    if game.x.player == GuestKey s0 then
        X

    else
        O



-- REPORT AND BLOCK


{-| s0 and s1 met: s0 left early, the game is over (aborted). -}
afterAGame : BackendModel
afterAGame =
    case theGame twoInAGame of
        Just game ->
            Ladder.abandon s0 game.id twoInAGame |> drop

        Nothing ->
            twoInAGame


bothJoin : BackendModel -> BackendModel
bothJoin model =
    model |> Ladder.join s0 |> drop |> Ladder.join s1 |> drop


safetyTests : List Test
safetyTests =
    let
        blocked =
            fromFrontend s0 (BlockPlayerToBackend (Ladder.refOf (GuestKey s1)) True) afterAGame
    in
    [ test "a player's reference never shows their session, and the game gives the opponent's" <|
        \_ ->
            let
                ref =
                    Ladder.refOf (GuestKey s1)

                sentToS0 =
                    theGame twoInAGame |> Maybe.map (\game -> (Ladder.toFrontendGame (GuestKey s0) game).opponent.ref)
            in
            ( String.length ref, String.contains "session" ref, sentToS0 == Just ref )
                |> Expect.equal ( 24, False, True )
    , test "a blocked player is never paired with the one who blocked them" <|
        \_ ->
            bothJoin blocked
                |> (\model -> ( SeqDict.size model.games, List.length model.queue, List.map .name (Ladder.myProfile s0 model).blocked ))
                |> Expect.equal ( 0, 2, [ (Ladder.myProfile s1 afterAGame).name ] )
    , test "unblocking lets them meet again" <|
        \_ ->
            blocked
                |> fromFrontend s0 (BlockPlayerToBackend (Ladder.refOf (GuestKey s1)) False)
                |> bothJoin
                |> (\model -> ( SeqDict.size model.games, (Ladder.myProfile s0 model).blocked ))
                |> Expect.equal ( 1, [] )
    , test "a blocked bot never takes the seat" <|
        \_ ->
            let
                withBots =
                    Ladder.tick (Effect.Time.millisToPosix t0) twoConnected |> drop

                ( kept, others ) =
                    case SeqDict.keys withBots.bots of
                        first :: rest ->
                            ( first, rest )

                        [] ->
                            ( "", [] )

                model =
                    { withBots | blocks = SeqDict.singleton (GuestKey s0) (List.map (\id -> { ref = Ladder.refOf (BotKey id), name = id }) others) }
                        |> Ladder.join s0
                        |> drop
                        |> (\m -> Ladder.tick (Effect.Time.millisToPosix (t0 + 11500)) m)
                        |> drop
            in
            theGame model
                |> Maybe.map (\game -> List.member (BotKey kept) [ game.x.player, game.o.player ])
                |> Expect.equal (Just True)
    , test "a report names a player the reporter met, and is kept; an unknown reference is ignored" <|
        \_ ->
            let
                reported =
                    afterAGame
                        |> fromFrontend s0 (ReportPlayerToBackend (Ladder.refOf (GuestKey s1)) OffensiveName)
                        |> fromFrontend s0 (ReportPlayerToBackend "unknown" Cheating)
            in
            List.map (\r -> ( r.target, r.name, r.reason )) reported.reports
                |> Expect.equal [ ( GuestKey s1, (Ladder.myProfile s1 afterAGame).name, OffensiveName ) ]
    , test "the players blocked as a guest stay blocked once signed in, and go with the account" <|
        \_ ->
            let
                registered =
                    Accounts.register s0 "Charlon" "secret1" blocked |> drop

                deleted =
                    Accounts.delete s0 "secret1" registered |> drop
            in
            ( List.length (Ladder.myProfile s0 registered).blocked
            , SeqDict.member (GuestKey s0) registered.blocks
            , SeqDict.size deleted.blocks
            )
                |> Expect.equal ( 1, False, 0 )
    ]



-- ACCOUNTS


day : Int
day =
    24 * 3600 * 1000


{-| t0 is 22:13:20 UTC: + 40 s is the start of a minute, the reminders' moment. -}
minuteStart : Int
minuteStart =
    40000


token : String
token =
    String.repeat 32 "ab"


backendUpdate : BackendMsg -> BackendModel -> BackendModel
backendUpdate msg model =
    Backend.update msg model |> drop


fromFrontend : SessionId -> ToBackend -> BackendModel -> BackendModel
fromFrontend sessionId msg model =
    Backend.updateFromFrontend sessionId c0 msg model |> drop


tickAt : Int -> BackendModel -> BackendModel
tickAt ms model =
    backendUpdate (BackendTick (Effect.Time.millisToPosix (t0 + ms))) model


{-| s0 came at t0, allowed notifications, then closed the app. -}
awayWithPhone : BackendModel
awayWithPhone =
    freshBackend
        |> backendUpdate (ClientConnected s0 c0)
        |> fromFrontend s0 (RegisterPushToBackend token FR)
        |> backendUpdate (ClientDisconnected s0 c0)


sentTo : SessionId -> BackendModel -> Int
sentTo sessionId model =
    SeqDict.get (GuestKey sessionId) model.remindersSent |> Maybe.withDefault 0


pushTests : List Test
pushTests =
    [ test "a phone's token is kept, moved to the session that sends it again, and a bad one refused" <|
        \_ ->
            let
                first =
                    freshBackend |> fromFrontend s0 (RegisterPushToBackend token FR)

                moved =
                    first |> fromFrontend s1 (RegisterPushToBackend token EN)

                bad =
                    freshBackend |> fromFrontend s0 (RegisterPushToBackend "not a token" FR)
            in
            Expect.equal
                ( SeqDict.get s0 first.pushDevices |> Maybe.map (\d -> ( d.token, d.language ))
                , ( SeqDict.member s0 moved.pushDevices, SeqDict.get s1 moved.pushDevices |> Maybe.map .language )
                , SeqDict.size bad.pushDevices
                )
                ( Just ( token, FR ), ( False, Just EN ), 0 )
    , test "an Android phone's FCM token goes to Google, an iPhone's to Apple" <|
        \_ ->
            let
                fcm =
                    "dQw4w9WgXcQ:APA91b" ++ String.repeat 30 "Ab_9-"

                envOf t =
                    freshBackend |> fromFrontend s0 (RegisterPushToBackend t FR) |> .pushDevices |> SeqDict.get s0 |> Maybe.map .env
            in
            Expect.equal
                [ envOf fcm, envOf token, envOf ("no colon" ++ String.repeat 30 "Ab_9-"), envOf "short:APA91b" ]
                [ Just "fcm", Just "prod", Nothing, Nothing ]
    , test "a token Apple calls dead is forgotten, not a newer one" <|
        \_ ->
            let
                registered =
                    freshBackend |> fromFrontend s0 (RegisterPushToBackend token FR)
            in
            Expect.equal
                ( registered |> backendUpdate (PushAnswered s0 token (Just "dead")) |> .pushDevices |> SeqDict.size
                , registered |> backendUpdate (PushAnswered s0 (String.repeat 32 "cd") (Just "dead")) |> .pushDevices |> SeqDict.size
                , registered |> backendUpdate (PushAnswered s0 token (Just "sent")) |> .pushDevices |> SeqDict.size
                )
                ( 0, 1, 1 )
    , test "reminders after 3 then 7 days, at the hour of the last visit, once each" <|
        \_ ->
            Expect.equal
                [ awayWithPhone |> tickAt (2 * day + minuteStart) |> sentTo s0
                , awayWithPhone |> tickAt (3 * day + 3600 * 1000 + minuteStart) |> sentTo s0
                , awayWithPhone |> tickAt (3 * day + minuteStart) |> sentTo s0
                , awayWithPhone |> tickAt (3 * day + minuteStart) |> tickAt (3 * day + minuteStart + 60000) |> sentTo s0
                , awayWithPhone |> tickAt (3 * day + minuteStart) |> tickAt (7 * day + minuteStart) |> sentTo s0
                , awayWithPhone |> tickAt (15 * day + minuteStart) |> sentTo s0
                ]
                [ 0, 0, 1, 1, 2, 3 ]
    , test "no reminder while the app is open, and coming back starts them over" <|
        \_ ->
            let
                reminded =
                    awayWithPhone |> tickAt (3 * day + minuteStart)
            in
            Expect.equal
                ( awayWithPhone |> backendUpdate (ClientConnected s0 c0) |> tickAt (3 * day + minuteStart) |> sentTo s0
                , reminded |> backendUpdate (ClientConnected s0 c0) |> sentTo s0
                )
                ( 0, 0 )
    , test "the reminder texts follow the rating" <|
        \_ ->
            let
                settled =
                    { name = "a", rating = { value = 1500, deviation = 60, volatility = 0.06 }, games = 30, wins = 15, draws = 0, losses = 15, lastSeen = Effect.Time.millisToPosix 0, xp = 0, xpDay = 0, curve = [] }

                newcomer =
                    { settled | rating = Rating.initial, games = 2 }
            in
            Expect.equal
                [ (Push.reminderNote 2 settled FR).body
                , (Push.reminderNote 1 newcomer EN).body
                , (Push.turnNote "g" "Bow" FR).body
                ]
                [ "Plus que 50 points avant " ++ (I18n.translations FR).tierGold ++ ". Une partie ?"
                , "A few more games and your rating becomes official."
                , "Bow a joué, tu as 30 secondes."
                ]
    ]


challenged : BackendModel
challenged =
    twoConnected |> Ladder.createChallenge s0 |> drop


codeOf : BackendModel -> String
codeOf model =
    SeqDict.keys model.challenges |> List.head |> Maybe.withDefault ""


challengeTests : List Test
challengeTests =
    [ test "the link starts an unrated game with whoever opens it" <|
        \_ ->
            let
                started =
                    challenged |> Ladder.acceptChallenge s1 (String.toLower (codeOf challenged)) |> drop

                done =
                    playOut 0 started

                profiles =
                    [ Ladder.myProfile s0 done, Ladder.myProfile s1 done ] |> List.map (\p -> ( p.games, p.rating == Rating.initial ))
            in
            Expect.equal
                ( ( String.length (codeOf challenged), theGame started |> Maybe.map .rated, SeqDict.size started.challenges )
                , ( SeqDict.size done.finishedGames, profiles )
                )
                ( ( 6, Just False, 0 ), ( 1, [ ( 0, True ), ( 0, True ) ] ) )
    , test "opening your own link keeps it open; an unknown code starts nothing" <|
        \_ ->
            Expect.equal
                ( challenged |> Ladder.acceptChallenge s0 (codeOf challenged) |> drop |> .challenges |> SeqDict.size
                , challenged |> Ladder.acceptChallenge s1 "ZZZZZZ" |> drop |> theGame
                , challenged |> Ladder.createChallenge s0 |> drop |> codeOf
                )
                ( 1, Nothing, codeOf challenged )
    , test "when the challenger has left, the friend waits and the game starts on their return" <|
        \_ ->
            let
                waiting =
                    challenged
                        |> Ladder.disconnected s0 c0
                        |> drop
                        |> Ladder.acceptChallenge s1 (codeOf challenged)
                        |> drop

                back =
                    waiting |> Ladder.connected s0 c0 |> drop
            in
            Expect.equal
                ( theGame waiting, SeqDict.values waiting.challenges |> List.map .accepter, theGame back |> Maybe.map .rated )
                ( Nothing, [ Just (GuestKey s1) ], Just False )
    ]


accountTests : List Test
accountTests =
    let
        registered =
            Accounts.register s0 "Charlon" "secret1" twoConnected |> drop
    in
    [ test "registering keeps the guest's profile under the chosen pseudo" <|
        \_ ->
            Ladder.myProfile s0 registered
                |> (\me -> ( me.name, me.signedIn ))
                |> Expect.equal ( "Charlon", True )
    , test "a pseudo can't be taken twice, whatever the case" <|
        \_ ->
            Accounts.register s1 "charlon" "secret2" registered
                |> drop
                |> Ladder.myProfile s1
                |> .signedIn
                |> Expect.equal False
    , test "logging out makes a new guest, logging back in finds the account" <|
        \_ ->
            registered
                |> Accounts.logout s0
                |> drop
                |> (\m -> ( Ladder.myProfile s0 m |> .signedIn, Accounts.login s0 "CHARLON" "secret1" m |> drop |> Ladder.myProfile s0 |> .name ))
                |> Expect.equal ( False, "Charlon" )
    , test "a wrong password is refused" <|
        \_ ->
            registered
                |> Accounts.logout s0
                |> drop
                |> Accounts.login s0 "Charlon" "wrong-password"
                |> drop
                |> Ladder.myProfile s0
                |> .signedIn
                |> Expect.equal False
    , test "an account from before pseudos logs in with its e-mail, and its password gets salted" <|
        \_ ->
            let
                legacy =
                    { profile =
                        { name = "Player olduser"
                        , rating = Rating.initial
                        , games = 0
                        , wins = 0
                        , draws = 0
                        , losses = 0
                        , lastSeen = Effect.Time.millisToPosix 0
                        , xp = 0
                        , xpDay = 0
                        , curve = []
                        }
                    , password = LegacySha256 (Crypto.Hash.sha256 "oldpass")
                    , legacyEmail = Just "old@example.com"
                    , sessions = []
                    }

                model =
                    { twoConnected | accounts = SeqDict.insert "legacy-1" legacy twoConnected.accounts }
                        |> Accounts.login s1 "Old@Example.com" "oldpass"
                        |> drop
            in
            ( Ladder.myProfile s1 model |> .name
            , SeqDict.get "legacy-1" model.accounts
                |> Maybe.map
                    (\account ->
                        case account.password of
                            Salted _ ->
                                True

                            _ ->
                                False
                    )
            )
                |> Expect.equal ( "Player olduser", Just True )
    , test "deleting the account turns its devices into guests and frees the pseudo" <|
        \_ ->
            registered
                |> Accounts.delete s0 "secret1"
                |> drop
                |> (\m -> ( Ladder.myProfile s0 m |> .signedIn, SeqDict.size m.accounts ))
                |> Expect.equal ( False, 0 )
    ]



-- END TO END


unsafeUrl : Url.Url
unsafeUrl =
    case Url.fromString "https://morpion.lamdera.app" of
        Just url ->
            url

        Nothing ->
            Debug.todo "Invalid url"


config : Effect.Test.Config ToBackend FrontendMsg FrontendModel ToFrontend BackendMsg BackendModel
config =
    { frontendApp = Frontend.app_
    , backendApp = Backend.app_
    , handleHttpRequest = always NetworkErrorResponse
    , handlePortToJs = always Nothing
    , handleFileUpload = always UnhandledFileUpload
    , handleMultipleFilesUpload = always UnhandledMultiFileUpload
    , domain = unsafeUrl
    }


phone : { width : Int, height : Int }
phone =
    { width = 390, height = 844 }


checkMe : (MyProfile -> Result String ()) -> FrontendModel -> Result String ()
checkMe check model =
    case model.me of
        Just me ->
            check me

        Nothing ->
            Err "no profile yet"


{-| Looking back at a finished game takes the moves off one by one (it used to empty the board).
-}
marksOnBoard : Int -> FrontendModel -> Result String ()
marksOnBoard wanted model =
    case model.frontendGame of
        Just (OfflineGame game) ->
            let
                marks =
                    List.concatMap .cells game.boards |> List.filter ((/=) Empty) |> List.length
            in
            if marks == wanted then
                Ok ()

            else
                Err (String.fromInt marks ++ " marks on the board, " ++ String.fromInt wanted ++ " expected")

        _ ->
            Err "no game on the phone"


inOnlineGame : String -> FrontendModel -> Result String ()
inOnlineGame who model =
    case ( model.route, model.frontendGame, model.challenge ) of
        ( GameRoute OnlineGameMode, Just (OnlineGame _), NoChallenge ) ->
            Ok ()

        _ ->
            Err (who ++ " is not in the game")


endToEndTests : List (Effect.Test.EndToEndTest ToBackend FrontendMsg FrontendModel ToFrontend BackendMsg BackendModel)
endToEndTests =
    [ Effect.Test.start "A guest plays online against whoever comes: a bot after a few seconds"
        (Time.millisToPosix t0)
        config
        [ Effect.Test.connectFrontend 0
            s0
            "/"
            phone
            (\client ->
                [ client.checkModel 1500
                    (checkMe
                        (\me ->
                            if Rating.label me.rating == "1500?" && me.name /= "" then
                                Ok ()

                            else
                                Err "the guest profile is wrong"
                        )
                    )
                , client.click 100 (Dom.id "start-online-game-button")
                , client.checkModel 13000
                    (\model ->
                        case model.frontendGame of
                            Just (OnlineGame game) ->
                                if game.opponent.name /= "" && game.me.name /= "" then
                                    Ok ()

                                else
                                    Err "names missing"

                            _ ->
                                Err "no online game after 13 s"
                    )
                , client.checkModel 8000
                    (\model ->
                        case model.frontendGame of
                            Just (OnlineGame game) ->
                                -- Whoever started, the bot has answered or opened by now
                                if game.currentPlayer == game.selfSide then
                                    Ok ()

                                else
                                    Err "still waiting for the bot"

                            _ ->
                                Err "the game is gone"
                    )
                ]
            )
        ]
    , Effect.Test.start "Two guests play each other and the board is the same on both screens"
        (Time.millisToPosix t0)
        config
        [ Effect.Test.connectFrontend 0
            s0
            "/"
            phone
            (\client0 ->
                [ client0.click 1200 (Dom.id "start-online-game-button")
                , Effect.Test.connectFrontend 0
                    s1
                    "/"
                    phone
                    (\client1 ->
                        [ client1.click 1300 (Dom.id "start-online-game-button")
                        , Effect.Test.checkState 500
                            (\data ->
                                let
                                    games =
                                        SeqDict.values data.frontends
                                            |> List.filterMap
                                                (\model ->
                                                    case model.frontendGame of
                                                        Just (OnlineGame game) ->
                                                            Just game

                                                        _ ->
                                                            Nothing
                                                )
                                in
                                case games of
                                    [ a, b ] ->
                                        if a.id == b.id && a.selfSide /= b.selfSide && a.opponent.name == b.me.name then
                                            Ok ()

                                        else
                                            Err "the two screens disagree"

                                    _ ->
                                        Err
                                            ("expected two players in one game, got "
                                                ++ String.fromInt (List.length games)
                                                ++ " at "
                                                ++ String.fromInt (Time.posixToMillis data.time - t0)
                                                ++ " ms, backend games "
                                                ++ String.fromInt (SeqDict.size data.backend.games)
                                                ++ ", queue "
                                                ++ String.fromInt (List.length data.backend.queue)
                                                ++ ", frontends "
                                                ++ String.fromInt (SeqDict.size data.frontends)
                                            )
                            )
                        ]
                    )
                ]
            )
        ]
    , Effect.Test.start "Two friends on one phone play a whole game, X and O in turn, then one more (Charles 25/12/2026)"
        (Time.millisToPosix t0)
        config
        [ Effect.Test.connectFrontend 0
            s0
            "/"
            phone
            (\client ->
                client.click 1500 (Dom.id "gameWithFriend")
                    :: List.map (\move -> client.click 100 (Frontend.cellId move.boardIndex move.cellIndex)) (Tuple.first friendGame)
                    ++ [ client.checkModel 100
                            (\model ->
                                case model.frontendGame of
                                    Just (OfflineGame game) ->
                                        if game.winner == (Tuple.second friendGame).winner && game.boards == (Tuple.second friendGame).boards then
                                            Ok ()

                                        else
                                            Err "the board is not the one they played"

                                    _ ->
                                        Err "no game on the phone"
                            )
                       , client.click 100 (Dom.id "undo-button")
                       , client.checkModel 100 (marksOnBoard (List.length (Tuple.first friendGame) - 1))
                       , client.click 100 (Dom.id "undo-button")
                       , client.checkModel 100 (marksOnBoard (List.length (Tuple.first friendGame) - 2))
                       , client.click 100 (Dom.id "redo-button")
                       , client.click 100 (Dom.id "redo-button")
                       , client.checkModel 100 (marksOnBoard (List.length (Tuple.first friendGame)))
                       , client.click 100 (Dom.id "friend-play-again")
                       , client.checkModel 100
                            (\model ->
                                case model.frontendGame of
                                    Just (OfflineGame game) ->
                                        if game.moveHistory == [] && game.currentPlayer == X then
                                            Ok ()

                                        else
                                            Err "the new game is not empty"

                                    _ ->
                                        Err "no second game"
                            )
                       ]
            )
        ]
    , Effect.Test.start "Find a player, challenge them, they accept and the game starts on both phones"
        (Time.millisToPosix t0)
        config
        [ Effect.Test.connectFrontend 0
            s0
            "/"
            phone
            (\ana ->
                [ ana.click 1500 (Dom.id "profile-chip")
                , ana.input 100 (Dom.id "account-name") "Zorglub7"
                , ana.input 100 (Dom.id "account-password") "secret1"
                , ana.click 100 (Dom.id "account-submit")
                , ana.checkModel 500 (checkMe (\me -> if me.name == "Zorglub7" then Ok () else Err "not registered"))
                , Effect.Test.connectFrontend 0
                    s1
                    "/"
                    phone
                    (\bob ->
                        [ bob.click 1500 (Dom.id "friends")
                        , bob.input 300 (Dom.id "friend-search") "ORGLU"
                        , bob.checkView 0 (Query.hasNot [ Selector.id "nobody-found" ])
                        , bob.input 500 (Dom.id "friend-search") "no such player"
                        , bob.checkView 0 (Query.hasNot [ Selector.id "nobody-found" ])
                        , bob.checkView 500 (Query.has [ Selector.id "nobody-found" ])
                        , bob.input 100 (Dom.id "friend-search") "ORGLU"
                        , bob.click 500 (Dom.id "friend-players-found-0")
                        , bob.checkView 0 (Query.has [ Selector.id "player-details", Selector.text "…" ])
                        , bob.checkView 500 (Query.find [ Selector.id "player-card" ] >> Query.has [ Selector.id "player-figures" ])
                        , bob.click 100 (Dom.id "player-card-close")
                        , bob.click 500 (Dom.id "invite-players-found-0")
                        , bob.checkModel 500 (\model -> if model.challenge == InvitedPlayer "Zorglub7" then Ok () else Err "the inviter does not wait")
                        , ana.click 500 (Dom.id "invite-accept")
                        , ana.checkModel 500 (inOnlineGame "the invited player")
                        , bob.checkModel 100 (inOnlineGame "the inviter")
                        ]
                    )
                ]
            )
        ]
    , Effect.Test.start "Two phones in a tournament: signed up, paired, a whole game, its points, and the next game by itself"
        (Time.millisToPosix (tournamentStart - 11 * 60000))
        config
        [ Effect.Test.connectFrontend 0
            s0
            "/"
            phone
            (\ana ->
                [ ana.click 1500 (Dom.id "tournament")
                , ana.click 500 (Dom.id "tournament-join")
                , ana.checkView 500 (Query.has [ Selector.id "tournament-in" ])
                , ana.checkModel 60000
                    (\model ->
                        if Maybe.map .what model.tournament.notice == Just TournamentSoon then
                            Ok ()

                        else
                            Err "not told that it starts soon"
                    )
                , Effect.Test.connectFrontend 0
                    s1
                    "/tournament"
                    phone
                    (\bob ->
                        [ ana.click 600000 (Dom.id "tournament-play")
                        , ana.checkView 200 (Query.has [ Selector.id "tournament-stop" ])
                        , bob.click 100 (Dom.id "tournament-play")
                        , ana.checkModel 500 (inTournamentGame "the first")
                        , bob.checkModel 0 (inTournamentGame "the second")
                        , Effect.Test.group
                            (List.concatMap
                                (\next -> [ ana.update 100 (CellClicked next), bob.update 100 (CellClicked next) ])
                                (Tuple.first friendGame)
                            )
                        , ana.checkView 500 (Query.has [ Selector.id "tournament-score" ])
                        , bob.checkView 0 (Query.has [ Selector.id "tournament-next" ])
                        , Effect.Test.checkState 500
                            (\data ->
                                case SeqDict.values data.backend.finishedGames of
                                    [ game ] ->
                                        [ game.x.player, game.o.player ]
                                            |> List.filterMap (\key -> SeqDict.get key data.backend.tournament.rows)
                                            |> List.map .points
                                            |> List.sort
                                            |> (\points ->
                                                    if points == [ 0, 2 ] then
                                                        Ok ()

                                                    else
                                                        Err "the points are wrong"
                                               )

                                    _ ->
                                        Err "one game expected"
                            )
                        , ana.checkModel 12000 (inTournamentGame "the first, for a second game")
                        , bob.checkModel 0 (inTournamentGame "the second, for a second game")
                        ]
                    )
                ]
            )
        ]
    , Effect.Test.start "Create an account, log out, log back in"
        (Time.millisToPosix t0)
        config
        [ Effect.Test.connectFrontend 0
            s0
            "/"
            phone
            (\client ->
                [ client.click 1500 (Dom.id "profile-chip")
                , client.input 100 (Dom.id "account-name") "Charlon"
                , client.input 100 (Dom.id "account-password") "secret1"
                , client.click 100 (Dom.id "account-submit")
                , client.checkModel 500 (checkMe (\me -> if me.signedIn && me.name == "Charlon" then Ok () else Err "not registered"))
                , client.click 100 (Dom.id "logout")
                , client.checkModel 500 (checkMe (\me -> if not me.signedIn && me.name /= "Charlon" then Ok () else Err "still signed in"))
                , client.checkModel 100 (\model -> if model.accountForm.mode == LoginMode then Ok () else Err "the logout doesn't open the login tab")
                , client.click 100 (Dom.id "tab-login")
                , client.input 100 (Dom.id "account-name") "charlon"
                , client.input 100 (Dom.id "account-password") "secret1"
                , client.click 100 (Dom.id "account-submit")
                , client.checkModel 500 (checkMe (\me -> if me.signedIn && me.name == "Charlon" then Ok () else Err "not logged back in"))
                ]
            )
        ]
    , Effect.Test.start "The Apple sheet made an empty account: « I already have an account » logs in to the real one, Apple id included"
        (Time.millisToPosix t0)
        config
        [ Effect.Test.connectFrontend 0
            s0
            "/"
            phone
            (\client ->
                [ client.click 1500 (Dom.id "profile-chip")
                , client.input 100 (Dom.id "account-name") "Charlon"
                , client.input 100 (Dom.id "account-password") "secret1"
                , client.click 100 (Dom.id "account-submit")
                , client.click 500 (Dom.id "logout")
                , Effect.Test.backendUpdate 500 (AppleChecked s0 AppleIn (Ok "apple-1"))
                , client.checkModel 500 (checkMe (\me -> if me.signedIn && me.apple && me.name /= "Charlon" then Ok () else Err "Apple didn't make an empty account"))
                , client.click 100 (Dom.id "apple-have-account")
                , client.input 100 (Dom.id "account-name") "Charlon"
                , client.input 100 (Dom.id "account-password") "secret1"
                , client.click 100 (Dom.id "account-submit")
                , client.checkModel 500 (checkMe (\me -> if me.signedIn && me.apple && me.hasPassword && me.name == "Charlon" then Ok () else Err "not on Charlon with Apple"))
                ]
            )
        ]
    , cutOffTest "A game that ended while the phone was cut off: the reconnection shows its ending"
        (\client ->
            [ Effect.Test.backendUpdate 100 (ClientConnected s0 client.clientId)
            , client.checkModel 500 (onlineGame (\_ game -> game.ending /= Nothing) "the reconnection doesn't show the ending")
            , client.click 100 (Dom.id "back-to-menu-button")
            , Effect.Test.backendUpdate 100 (ClientConnected s0 client.clientId)
            , client.checkModel 500
                (\model ->
                    if model.route == HomeRoute then
                        Ok ()

                    else
                        Err "a later reconnection pulls the player back into the finished game"
                )
            ]
        )
    , cutOffTest "Forfeit on a game that already ended shows its ending"
        (\client ->
            [ client.click 100 (Dom.id "forfeit-button")
            , client.click 100 (Dom.id "forfeit-confirm")
            , client.checkModel 500 (onlineGame (\_ game -> game.ending /= Nothing) "Forfeit does nothing")
            ]
        )
    , replayTest
    ]


{-| Two guests play a whole game. One watches it again from the result window, then from « My games »; a stranger with
the replay's address gets nothing.
-}
replayTest : Effect.Test.EndToEndTest ToBackend FrontendMsg FrontendModel ToFrontend BackendMsg BackendModel
replayTest =
    let
        moves =
            Tuple.first friendGame

        total =
            List.length moves

        isX model =
            case model.frontendGame of
                Just (OnlineGame game) ->
                    game.selfSide == X

                _ ->
                    False

        showsReplay position boards client =
            client.checkView 100
                (Query.find [ Selector.id "replay-position" ]
                    >> Query.has [ Selector.text ("Move " ++ String.fromInt position ++ " / " ++ String.fromInt total) ]
                )
                :: (case boards of
                        Just expected ->
                            [ client.checkModel 0
                                (\model ->
                                    case model.replay of
                                        ReplayOpen replay ->
                                            if replay.boards == expected then
                                                Ok ()

                                            else
                                                Err "the replay shows another board"

                                        _ ->
                                            Err "no replay"
                                )
                            ]

                        Nothing ->
                            []
                   )

        noResultWindow client =
            client.checkView 0 (Query.hasNot [ Selector.id "online-result" ])
    in
    Effect.Test.start "Watch the game that just ended again, find it in My games, step through it"
        (Time.millisToPosix t0)
        config
        [ Effect.Test.connectFrontend 0
            s0
            "/"
            phone
            (\client0 ->
                [ client0.click 1500 (Dom.id "profile-chip")
                , client0.click 100 (Dom.id "my-games")
                , client0.checkView 500 (Query.has [ Selector.id "no-games" ])
                , client0.click 100 (Dom.id "my-games-back")
                , client0.click 100 (Dom.id "account-back")
                , client0.click 100 (Dom.id "start-online-game-button")
                , Effect.Test.connectFrontend 0
                    s1
                    "/"
                    phone
                    (\client1 ->
                        [ client1.click 1300 (Dom.id "start-online-game-button")
                        , Effect.Test.andThen 500
                            (\data ->
                                let
                                    ( clientX, clientO ) =
                                        if SeqDict.get client0.clientId data.frontends |> Maybe.map isX |> Maybe.withDefault False then
                                            ( client0, client1 )

                                        else
                                            ( client1, client0 )
                                in
                                List.indexedMap
                                    (\index move ->
                                        (if modBy 2 index == 0 then
                                            clientX

                                         else
                                            clientO
                                        ).click
                                            300
                                            (Frontend.cellId move.boardIndex move.cellIndex)
                                    )
                                    moves
                            )
                        , client0.checkView 500 (Query.has [ Selector.id "online-result" ])
                        , client0.click 100 (Dom.id "watch-again")
                        , Effect.Test.group (showsReplay total (Just (Tuple.second friendGame).boards) client0)
                        , noResultWindow client0
                        , client0.click 100 (Dom.id "replay-previous")
                        , client0.click 100 (Dom.id "replay-previous")
                        , Effect.Test.group (showsReplay (total - 2) Nothing client0)
                        , client0.click 100 (Dom.id "replay-next")
                        , Effect.Test.group (showsReplay (total - 1) Nothing client0)
                        , client0.click 100 (Dom.id "replay-first")
                        , Effect.Test.group (showsReplay 0 (Just emptyPlay.boards) client0)
                        , client0.click 100 (Dom.id "replay-play")
                        , Effect.Test.group (showsReplay 3 Nothing { client0 | checkView = \_ -> client0.checkView 2200 })
                        , client0.click 0 (Dom.id "replay-play")
                        , Effect.Test.group (showsReplay 3 Nothing { client0 | checkView = \_ -> client0.checkView 3000 })
                        , client0.click 100 (Dom.id "replay-back")
                        , client0.checkView 100 (Query.has [ Selector.id "online-result" ])
                        , client0.click 100 (Dom.id "watch-again")
                        , client0.navigateBack 500
                        , client0.checkView 100 (Query.has [ Selector.id "online-result" ])
                        , client0.click 100 (Dom.id "back-to-menu-button")
                        , client0.click 100 (Dom.id "profile-chip")
                        , client0.click 100 (Dom.id "my-games")
                        , client0.click 500 (Dom.id "my-game-0")
                        , Effect.Test.group (showsReplay total (Just (Tuple.second friendGame).boards) client0)
                        , client0.update 100 KeyLeft
                        , Effect.Test.group (showsReplay (total - 1) Nothing client0)
                        , client0.update 100 KeyRight
                        , Effect.Test.group (showsReplay total Nothing client0)
                        , client0.click 100 (Dom.id "replay-back")
                        , client0.checkView 500 (Query.has [ Selector.id "my-games-list" ])
                        , Effect.Test.andThen 100
                            (\data ->
                                case data.backend.history of
                                    [ record ] ->
                                        let
                                            address =
                                                case record.id of
                                                    Id uuid ->
                                                        "/games/" ++ UUID.toString uuid
                                        in
                                        [ Effect.Test.connectFrontend 0
                                            (Effect.Lamdera.sessionIdFromString "stranger")
                                            address
                                            phone
                                            (\stranger ->
                                                [ stranger.checkView 1500 (Query.find [ Selector.id "replay-note" ] >> Query.has [ Selector.text (I18n.translations EN).replayMissing ]) ]
                                            )
                                        , Effect.Test.connectFrontend 0
                                            s1
                                            address
                                            phone
                                            (\again -> [ Effect.Test.group (showsReplay total Nothing { again | checkView = \_ -> again.checkView 1500 }) ])
                                        ]

                                    _ ->
                                        [ Effect.Test.checkState 0 (\_ -> Err "one game should be kept") ]
                            )
                        ]
                    )
                ]
            )
        ]


onlineGame : (FrontendModel -> FrontendOnlineGame -> Bool) -> String -> FrontendModel -> Result String ()
onlineGame check problem model =
    case model.frontendGame of
        Just (OnlineGame game) ->
            if check model game then
                Ok ()

            else
                Err problem

        _ ->
            Err "no online game"


{-| Raphael's game of 16/12: two guests play, then nothing from the server reaches them between 5 and 50 s, and the
turn runs out meanwhile. The steps given start at 52 s or so, with the first player's screen still at 0.
-}
cutOffTest name steps =
    let
        app =
            Backend.app_

        cut ( model, cmd ) =
            let
                sinceStart =
                    Effect.Time.posixToMillis model.now - t0
            in
            if sinceStart > 5000 && sinceStart < 50000 then
                ( model, Effect.Command.none )

            else
                ( model, cmd )
    in
    Effect.Test.start name
        (Time.millisToPosix t0)
        { config | backendApp = { app | update = \msg model -> cut (app.update msg model) } }
        [ Effect.Test.connectFrontend 0
            s0
            "/"
            phone
            (\client0 ->
                [ client0.click 1200 (Dom.id "start-online-game-button")
                , Effect.Test.connectFrontend 0
                    s1
                    "/"
                    phone
                    (\client1 ->
                        [ client1.click 1300 (Dom.id "start-online-game-button")
                        , client0.checkModel 1000 (onlineGame (\_ game -> game.ending == Nothing) "the game is over at once")
                        , Effect.Test.backendUpdate 3000 (ClientDisconnected s0 client0.clientId)
                        , Effect.Test.backendUpdate 0 (ClientDisconnected s1 client1.clientId)
                        , client0.checkModel 45000
                            (onlineGame
                                (\model game ->
                                    (game.ending == Nothing)
                                        && (Effect.Time.posixToMillis model.now > Effect.Time.posixToMillis game.turnDeadline)
                                )
                                "the screen should still show the game at 0"
                            )
                        ]
                            ++ steps client0
                    )
                ]
            )
        ]



feedbackTests : List Test
feedbackTests =
    let
        charles =
            Accounts.register s0 "Charlon" "secret1" twoConnected |> drop |> Admins.pin

        friend =
            Accounts.register s1 "Ami" "secret2" charles |> drop

        say sessionId text model =
            Feedback.receive sessionId c0 { text = text, context = "page : accueil", shot = "" } model |> drop
    in
    [ test "the account named Charlon is pinned as admin, by id: a rename keeps it" <|
        \_ ->
            ( Admins.isAdmin s0 charles
            , Admins.isAdmin s1 friend
            , Ladder.rename s0 "Charles2" charles |> Result.map (drop >> Admins.isAdmin s0) |> Result.withDefault False
            )
                |> Expect.equal ( True, False, True )
    , test "another account named Charlon later is not admin" <|
        \_ ->
            let
                renamed =
                    Ladder.rename s0 "Charles2" charles |> Result.map drop |> Result.withDefault charles

                impostor =
                    Accounts.register s1 "charlon" "secret3" renamed |> drop |> Admins.pin
            in
            ( Ladder.myProfile s1 impostor |> .name, Admins.isAdmin s1 impostor )
                |> Expect.equal ( "charlon", False )
    , test "a feedback is kept with its sender, trusted only for an admin or a trusted account" <|
        \_ ->
            let
                said =
                    friend |> say s0 "the board froze" |> say s1 "a bug"
            in
            said.feedbacks
                |> List.map (\f -> ( f.name, f.text, f.trusted ))
                |> Expect.equal [ ( "Ami", "a bug", False ), ( "Charlon", "the board froze", True ) ]
    , test "an admin trusts an account by pseudo, then its feedbacks are trusted" <|
        \_ ->
            friend
                |> Feedback.trust s0 c0 "AMI" True
                |> drop
                |> say s1 "hello"
                |> .feedbacks
                |> List.map .trusted
                |> Expect.equal [ True ]
    , test "only an admin can change the trusted list" <|
        \_ ->
            friend
                |> Feedback.trust s1 c1 "Ami" True
                |> drop
                |> .trusted
                |> Expect.equal []
    , test "an empty feedback is not kept, and at most 6 an hour from one player" <|
        \_ ->
            List.foldl (\i m -> say s1 ("bug " ++ String.fromInt i) m) (say s1 "  " friend) (List.range 1 8)
                |> .feedbacks
                |> List.length
                |> Expect.equal 6
    , test "a picture that is not a JPEG data URL is dropped" <|
        \_ ->
            Feedback.receive s1 c1 { text = "x", context = "", shot = "javascript:alert(1)" } friend
                |> drop
                |> .feedbacks
                |> List.map .hasShot
                |> Expect.equal [ False ]
    ]


updateTests : List Test
updateTests =
    [ test "an app as new as the newest needs nothing; build 0 (unknown) never asks" <|
        \_ ->
            ( AppVersions.updateFor "ios" { version = "1.0", build = 0, channel = "adhoc" }
            , AppVersions.updateFor "web" { version = "", build = 1, channel = "store" }
            )
                |> Expect.equal ( Nothing, Nothing )
    ]



{-| A game that ended on this phone, seen by its X, with these small boards won by each side.
-}
endedOnline : GameResult -> EndReason -> List (Maybe PlayerSide) -> FrontendGame
endedOnline result reason winners =
    let
        seat =
            { name = "Ana", rating = Rating.initial, ref = "a" }
    in
    OnlineGame
        { id = Id (UUID.forName "game" UUID.dnsNamespace)
        , me = seat
        , opponent = seat
        , boards = List.map (\winner -> { cells = List.repeat 9 Empty, winner = winner }) winners
        , currentPlayer = X
        , selfSide = X
        , activeBoard = Nothing
        , lastMove = Nothing
        , moveHistory = []
        , currentMoveIndex = -1
        , winner = Nothing
        , gameResult = Nothing
        , turnDeadline = Time.millisToPosix 0
        , serverNow = Time.millisToPosix 0
        , opponentAway = False
        , ending = Just { result = result, reason = reason, ratingBefore = Rating.initial, ratingAfter = Rating.initial, xpGained = 0, xpTotal = 0 }
        , rated = True
        , replayable = False
        , tournament = Nothing
        }


achievementTests : List Test
achievementTests =
    let
        ids =
            List.map Tuple.first

        me games wins value deviation =
            { name = "Ana"
            , rating = { value = value, deviation = deviation, volatility = 0.06 }
            , games = games
            , wins = wins
            , draws = 0
            , losses = 0
            , xp = 0
            , curve = []
            , signedIn = True
            , rank = Nothing
            , blocked = []
            , admin = False
            , apple = False
            , hasPassword = True
            }

        x =
            Just X

        o =
            Just O

        open =
            Nothing
    in
    [ test "a newcomer has nothing" <|
        \_ -> Achievements.fromProfile (me 0 0 1500 350) |> Expect.equal []
    , test "the wins count towards 10, 50 and 100" <|
        \_ ->
            Achievements.fromProfile (me 40 25 1500 80)
                |> Expect.equal [ ( "first_game", 100 ), ( "first_win", 100 ), ( "wins_10", 100 ), ( "wins_50", 50 ), ( "wins_100", 25 ) ]
    , test "a tier gives the ones below it, and none while the rating is a guess" <|
        \_ ->
            ( Achievements.fromProfile (me 40 25 1900 80) |> ids |> List.filter (String.startsWith "tier_")
            , Achievements.fromProfile (me 2 2 1900 300) |> ids |> List.filter (String.startsWith "tier_")
            )
                |> Expect.equal ( [ "tier_gold", "tier_platinum", "tier_diamond" ], [] )
    , test "won without giving up a board, won from behind, won on time" <|
        \_ ->
            ( Achievements.fromGame (endedOnline Won ByBoard [ x, x, x, open, open, open, open, open, open ]) |> ids
            , Achievements.fromGame (endedOnline Won ByBoard [ x, x, x, o, o, open, o, o, open ]) |> ids
            , Achievements.fromGame (endedOnline Won ByTimeout [ open, open, open, open, open, open, open, open, open ]) |> ids
            )
                |> Expect.equal ( [ "first_game", "first_win", "clean_win" ], [ "first_game", "first_win", "comeback" ], [ "first_game", "first_win" ] )
    , test "a lost game counts as played, an aborted one as nothing" <|
        \_ ->
            ( Achievements.fromGame (endedOnline Lost ByBoard [ o, o, o ]) |> ids
            , Achievements.fromGame (endedOnline Draw ByAbort []) |> ids
            )
                |> Expect.equal ( [ "first_game" ], [] )
    , test "every achievement given is one Game Center knows" <|
        \_ ->
            [ Achievements.fromProfile (me 200 150 2100 60)
            , Achievements.fromGame (endedOnline Won ByBoard [ x, x, x ])
            , Achievements.fromGame (endedOnline Won ByBoard [ x, x, x, o, o, o, o ])
            ]
                |> List.concatMap ids
                |> List.filter (\id -> not (List.member id Achievements.all))
                |> Expect.equal []
    ]


{-| Two guests who played each other, the first following the second. -}
following : BackendModel
following =
    playOut 0 twoInAGame |> Friends.follow s0 (Ladder.refOf (GuestKey s1)) True |> drop


playerTests : List Test
playerTests =
    let
        daySeconds =
            24 * 3600

        profile sessionId model =
            Ladder.profileOf (Ladder.keyOf sessionId model) model

        card sessionId other model =
            Friends.details sessionId (Ladder.refOf (Ladder.keyOf other model)) model

        friendly =
            challenged |> Ladder.acceptChallenge s1 (codeOf challenged) |> drop |> playOut 0

        rated seconds after =
            Curve.add { startedAt = (seconds - 300) * 1000, endedAt = seconds * 1000, before = 1500, after = after }
    in
    [ test "the first rated game draws two points, before and after; the next ones add one" <|
        \_ ->
            []
                |> rated 10000 1587.6
                |> rated 20000 1540.2
                |> Expect.equal [ { at = 20000, rating = 1540 }, { at = 10000, rating = 1588 }, { at = 9700, rating = 1500 } ]
    , test "old points thin out: the newest 60 stay, then the last of each day, 240 in all" <|
        \_ ->
            let
                -- Ten games a day, the newest at the end of day 1000
                curve days =
                    List.range 0 (days * 10 - 1)
                        |> List.map (\i -> { at = 1000 * daySeconds - 1 - i * (daySeconds // 10), rating = 2000 - i })
                        |> Curve.thin

                twenty =
                    curve 20
            in
            ( List.length twenty, List.map .rating (List.drop 58 twenty) |> List.take 4, List.length (curve 400) )
                |> Expect.equal ( 60 + 14, [ 1942, 1941, 1940, 1930 ], 240 )
    , test "a rated game moves both curves to the ratings it gave, a friendly one neither" <|
        \_ ->
            let
                ends sessionId model =
                    ( (profile sessionId model).curve |> List.map .rating
                    , [ round (profile sessionId model).rating.value, 1500 ]
                    )

                follows ( curve, ratings ) =
                    curve == ratings
            in
            ( [ s0, s1 ] |> List.map (\sessionId -> follows (ends sessionId playedOut))
            , [ s0, s1 ] |> List.map (\sessionId -> (profile sessionId friendly).curve)
            )
                |> Expect.equal ( [ True, True ], [ [], [] ] )
    , test "my profile carries my curve" <|
        \_ ->
            (Ladder.myProfile s0 playedOut).curve |> Expect.equal (profile s0 playedOut).curve
    , test "a player's card counts my games against them, each from its own side" <|
        \_ ->
            let
                against sessionId other =
                    card sessionId other playedOut |> Maybe.map (.against >> (\{ wins, draws, losses } -> [ wins, draws, losses ]))
            in
            ( against s0 s1, against s1 s0 |> Maybe.map List.reverse )
                |> Expect.all
                    [ \( a, b ) -> Expect.equal a b
                    , \( a, _ ) -> Maybe.map List.sum a |> Expect.equal (Just 1)
                    ]
    , test "their games against others are not in it" <|
        \_ ->
            let
                s2 =
                    Effect.Lamdera.sessionIdFromString "session-card-2"

                third =
                    Ladder.connected s2 (Effect.Lamdera.clientIdFromString "client-card-2") playedOut |> drop
            in
            card s2 s0 third
                |> Maybe.map (\details -> ( details.games, details.against ))
                |> Expect.equal (Just ( 1, { wins = 0, draws = 0, losses = 0 } ))
    , test "an unknown reference has no card, and a card never carries more than the public reference" <|
        \_ ->
            ( Friends.details s0 "nobody" playedOut, card s0 s1 playedOut |> Maybe.map .ref )
                |> Expect.equal ( Nothing, Just (Ladder.refOf (Ladder.keyOf s1 playedOut)) )
    ]


friendTests : List Test
friendTests =
    let
        s2 =
            Effect.Lamdera.sessionIdFromString "session-friend-2"

        names =
            List.map .name

        lists sessionId model =
            Friends.list (Ladder.keyOf sessionId model) model

        nameOf sessionId model =
            (Ladder.myProfile sessionId model).name

        invited =
            following |> Friends.invite s0 (Ladder.refOf (GuestKey s1)) |> drop

        botsHere model =
            SeqDict.keys model.bots |> List.filter (\id -> Friends.presence (BotKey id) model == PresenceOnline)

        withBots =
            Ladder.tick (Effect.Time.millisToPosix (t0 + 1000)) twoConnected |> drop
    in
    [ test "I follow a player: they are in my list, I am in their followers, nobody had to accept" <|
        \_ ->
            ( (lists s0 following).following |> List.map (\row -> ( row.name, row.presence, row.followed ))
            , (lists s1 following).followers |> List.map (\row -> ( row.name, row.presence, row.followed ))
            )
                |> Expect.equal
                    ( [ ( nameOf s1 following, PresenceOnline, True ) ], [ ( nameOf s0 following, PresenceOnline, False ) ] )
    , test "unfollowing empties both lists" <|
        \_ ->
            let
                after =
                    following |> Friends.follow s0 (Ladder.refOf (GuestKey s1)) False |> drop
            in
            ( (lists s0 after).following, (lists s1 after).followers, SeqDict.size after.follows ) |> Expect.equal ( [], [], 0 )
    , test "an unknown reference, or my own, follows nobody" <|
        \_ ->
            following
                |> Friends.follow s1 "nobody" True
                |> drop
                |> Friends.follow s1 (Ladder.refOf (GuestKey s1)) True
                |> drop
                |> lists s1
                |> .following
                |> Expect.equal []
    , test "both make an account: the lists follow them" <|
        \_ ->
            let
                after =
                    following |> Accounts.register s0 "Charlon" "secret1" |> drop |> Accounts.register s1 "Marion7" "secret2" |> drop
            in
            ( names (lists s0 after).following, names (lists s1 after).followers ) |> Expect.equal ( [ "Marion7" ], [ "Charlon" ] )
    , test "a deleted account leaves every list" <|
        \_ ->
            following
                |> Accounts.register s1 "Marion7" "secret2"
                |> drop
                |> Accounts.delete s1 "secret2"
                |> drop
                |> (\after -> ( (lists s0 after).following, SeqDict.size after.follows ))
                |> Expect.equal ( [], 0 )
    , test "a block ends following, and refuses it" <|
        \_ ->
            let
                after =
                    following |> Ladder.block s1 (Ladder.refOf (GuestKey s0)) True |> drop
            in
            ( (lists s0 after).following
            , after |> Friends.follow s0 (Ladder.refOf (GuestKey s1)) True |> drop |> lists s0 |> .following
            )
                |> Expect.equal ( [], [] )
    , test "an account is found by a piece of its name, whatever the case, never myself" <|
        \_ ->
            let
                after =
                    twoConnected |> Accounts.register s1 "Marion7" "secret2" |> drop
            in
            ( Friends.search s0 "ARIO" after |> names, Friends.search s1 "marion7" after |> names, Friends.search s0 "m" after )
                |> Expect.equal ( [ "Marion7" ], [], [] )
    , test "an invitation is for one player, who starts an unrated game" <|
        \_ ->
            let
                stranger =
                    invited |> Ladder.acceptChallenge s2 (codeOf invited) |> drop

                accepted =
                    invited |> Ladder.acceptChallenge s1 (codeOf invited) |> drop
            in
            ( theGame stranger, theGame accepted |> Maybe.map .rated, SeqDict.size accepted.challenges )
                |> Expect.equal ( Nothing, Just False, 0 )
    , test "declined or cancelled, it is gone" <|
        \_ ->
            ( invited |> Friends.decline s1 (codeOf invited) |> drop |> .challenges |> SeqDict.size
            , invited |> Ladder.cancelChallenge s0 |> drop |> .challenges |> SeqDict.size
            , invited |> Friends.decline s2 (codeOf invited) |> drop |> .challenges |> SeqDict.size
            )
                |> Expect.equal ( 0, 0, 1 )
    , test "some bots are there, most are not, and not the same ones all day" <|
        \_ ->
            let
                hour n =
                    botsHere (at (n * 3600 * 1000) withBots)

                share =
                    List.length (hour 5) * 100 // max 1 (SeqDict.size withBots.bots)
            in
            Expect.all
                [ \_ -> Expect.atLeast 4 share
                , \_ -> Expect.atMost 30 share
                , \_ -> Expect.notEqual (hour 5) (hour 9)
                ]
                ()
    , test "a bot that is there takes the invitation; once cancelled, it does not" <|
        \_ ->
            case botsHere (at (5 * 3600 * 1000) withBots) of
                botId :: _ ->
                    let
                        asked =
                            at (5 * 3600 * 1000) withBots |> Friends.invite s0 (Ladder.refOf (BotKey botId)) |> drop

                        code =
                            codeOf asked
                    in
                    ( asked |> Friends.botAccepts code |> drop |> theGame |> Maybe.map .rated
                    , asked |> Ladder.cancelChallenge s0 |> drop |> Friends.botAccepts code |> drop |> theGame
                    )
                        |> Expect.equal ( Just False, Nothing )

                [] ->
                    Expect.fail "no bot there"
    ]


levelTests : List Test
levelTests =
    let
        xpOf sessionId model =
            (Ladder.myProfile sessionId model).xp

        played =
            playOut 0 twoInAGame

        fourMovesIn =
            playOut 78 twoInAGame
    in
    [ test "level 2 at 100, level 3 at 220" <|
        \_ ->
            List.map Levels.levelOf [ 0, 99, 100, 219, 220 ]
                |> Expect.equal [ 1, 1, 2, 2, 3 ]
    , test "how far into the level" <|
        \_ -> Levels.progress 130 |> Expect.equal { level = 2, done = 30, needed = 120 }
    , test "a lost game still gives some, a won one more" <|
        \_ ->
            ( Levels.gain { result = Lost, smallBoards = 2, firstToday = False }
            , Levels.gain { result = Won, smallBoards = 3, firstToday = True }
            )
                |> Expect.equal ( 26, 74 )
    , test "both players of a game played to its end gain, and see it in the ending" <|
        \_ ->
            case SeqDict.values played.finishedGames of
                [ game ] ->
                    let
                        shown sessionId =
                            (Ladder.toFrontendGame (Ladder.keyOf sessionId played) game).ending
                                |> Maybe.map (\ending -> ( ending.xpGained >= 45, ending.xpTotal ))
                    in
                    ( shown s0, shown s1 )
                        |> Expect.equal ( Just ( True, xpOf s0 played ), Just ( True, xpOf s1 played ) )

                _ ->
                    Expect.fail "one finished game expected"
    , test "whoever leaves gains nothing, the other does" <|
        \_ ->
            case theGame fourMovesIn of
                Just game ->
                    let
                        after =
                            Ladder.abandon s0 game.id fourMovesIn |> drop
                    in
                    ( xpOf s0 after, xpOf s1 after >= 65 ) |> Expect.equal ( 0, True )

                Nothing ->
                    Expect.fail "a game expected"
    , test "a friend's game gives some too, and the first-game bonus comes once a day" <|
        \_ ->
            let
                again =
                    played
                        |> Ladder.createChallenge s0
                        |> drop
                        |> (\model -> Ladder.acceptChallenge s1 (codeOf model) model |> drop)
                        |> playOut 0

                -- Both players' gains, but for the small boards they won: 20 each, 20 between them for the result
                gains =
                    SeqDict.values again.finishedGames
                        |> List.filterMap
                            (\game ->
                                Maybe.map
                                    (\ending ->
                                        ending.xXp.gained
                                            + ending.oXp.gained
                                            - 3
                                            * List.length (List.filter (\board -> board.winner /= Nothing) game.play.boards)
                                    )
                                    game.ending
                            )
            in
            List.sort gains |> Expect.equal [ 60, 110 ]
    ]


appleTests : List Test
appleTests =
    let
        apple sessionId sub model =
            Accounts.appleChecked sessionId AppleIn (Ok sub) model |> drop

        me sessionId model =
            Ladder.myProfile sessionId model

        guestName =
            me s0 twoConnected |> .name

        viaApple =
            apple s0 "apple-1" twoConnected
    in
    [ test "a guest continuing with Apple becomes an account: its pseudo, no password, linked" <|
        \_ ->
            me s0 viaApple
                |> (\p -> ( p.name, ( p.signedIn, p.apple, p.hasPassword ) ))
                |> Expect.equal ( guestName, ( True, True, False ) )
    , test "the same Apple id on another device signs in to that account" <|
        \_ ->
            apple s1 "apple-1" viaApple
                |> me s1
                |> (\p -> ( p.name, p.signedIn ))
                |> Expect.equal ( guestName, True )
    , test "an account with a password gets Apple linked, and keeps its password" <|
        \_ ->
            Accounts.register s1 "Joueuse" "secret1" viaApple
                |> drop
                |> apple s1 "apple-2"
                |> me s1
                |> (\p -> ( p.name, p.apple, p.hasPassword ))
                |> Expect.equal ( "Joueuse", True, True )
    , test "an account holds one Apple id; an Apple id one account" <|
        \_ ->
            let
                joueuse =
                    Accounts.register s1 "Joueuse" "secret1" viaApple |> drop |> apple s1 "apple-2"
            in
            ( apple s1 "apple-3" joueuse |> .appleIds |> SeqDict.size
            , apple s1 "apple-1" joueuse |> me s1 |> .name
            )
                |> Expect.equal ( 2, "Joueuse" )
    , test "an account made with Apple chooses a first password, then signs in with it" <|
        \_ ->
            viaApple
                |> Accounts.setPassword s0 "nouveau1"
                |> drop
                |> Accounts.logout s0
                |> drop
                |> Accounts.login s0 guestName "nouveau1"
                |> drop
                |> me s0
                |> (\p -> ( p.signedIn, p.hasPassword ))
                |> Expect.equal ( True, True )
    , test "only the first password needs no old one" <|
        \_ ->
            Accounts.register s1 "Joueuse" "secret1" twoConnected
                |> drop
                |> Accounts.setPassword s1 "autre12"
                |> drop
                |> Accounts.logout s1
                |> drop
                |> Accounts.login s1 "Joueuse" "autre12"
                |> drop
                |> me s1
                |> .signedIn
                |> Expect.equal False
    , test "a fresh token of its own Apple id deletes an account without password; another one does not" <|
        \_ ->
            ( Accounts.appleChecked s0 AppleDelete (Ok "apple-9") viaApple |> drop |> (\m -> ( SeqDict.size m.accounts, me s0 m |> .signedIn ))
            , Accounts.appleChecked s0 AppleDelete (Ok "apple-1") viaApple |> drop |> (\m -> ( SeqDict.size m.accounts + SeqDict.size m.appleIds, me s0 m |> .signedIn ))
            )
                |> Expect.equal ( ( 1, True ), ( 0, False ) )
    , test "a token the relay refused changes nothing" <|
        \_ ->
            Accounts.appleChecked s0 AppleIn (Err Effect.Http.NetworkError) twoConnected
                |> drop
                |> me s0
                |> .signedIn
                |> Expect.equal False
    , test "a guest whose pseudo an account took gets a number after it" <|
        \_ ->
            let
                taken =
                    Accounts.register s1 "Doublon" "secret1" twoConnected |> drop

                guestCalledDoublon =
                    { taken | guests = SeqDict.update s0 (Maybe.map (\g -> { g | name = "Doublon" })) taken.guests }
            in
            apple s0 "apple-1" guestCalledDoublon
                |> me s0
                |> .name
                |> Expect.equal "Doublon2"
    , test "an account with a password takes the Apple id of an empty account the Apple sheet made; the empty one goes, its devices follow" <|
        \_ ->
            Accounts.register s1 "Charlon" "secret1" viaApple
                |> drop
                |> apple s1 "apple-1"
                |> (\m ->
                        ( ( me s1 m |> (\p -> ( p.name, p.apple, p.hasPassword ))
                          , me s0 m |> (\p -> ( p.name, p.signedIn ))
                          )
                        , ( SeqDict.size m.accounts, SeqDict.size m.appleIds )
                        )
                   )
                |> Expect.equal ( ( ( "Charlon", True, True ), ( "Charlon", True ) ), ( 1, 1 ) )
    , test "an account made with Apple that has played keeps its Apple id" <|
        \_ ->
            let
                played =
                    { viaApple
                        | accounts =
                            SeqDict.map (\_ a -> { a | profile = (\p -> { p | games = 1 }) a.profile }) viaApple.accounts
                    }
            in
            Accounts.register s1 "Charlon" "secret1" played
                |> drop
                |> apple s1 "apple-1"
                |> (\m -> ( me s1 m |> .apple, me s0 m |> .name, SeqDict.size m.accounts ))
                |> Expect.equal ( False, guestName, 2 )
    , test "from an empty account made with Apple, logging in to another account takes the Apple id along; the empty one goes" <|
        \_ ->
            Accounts.register s1 "Charlon" "secret1" viaApple
                |> drop
                |> Accounts.logout s1
                |> drop
                |> Accounts.login s0 "Charlon" "secret1"
                |> drop
                |> (\m -> ( me s0 m |> (\p -> ( p.name, p.apple, p.hasPassword )), SeqDict.size m.accounts, SeqDict.size m.appleIds ))
                |> Expect.equal ( ( "Charlon", True, True ), 1, 1 )
    , test "from the empty account, a wrong password changes nothing, and an account made with Apple that has played logs out first" <|
        \_ ->
            let
                charlon =
                    Accounts.register s1 "Charlon" "secret1" viaApple |> drop |> Accounts.logout s1 |> drop

                played =
                    { charlon
                        | accounts =
                            SeqDict.map
                                (\_ a ->
                                    if a.password == NoPassword then
                                        { a | profile = (\p -> { p | games = 1 }) a.profile }

                                    else
                                        a
                                )
                                charlon.accounts
                    }
            in
            ( Accounts.login s0 "Charlon" "wrong12" charlon |> drop |> me s0 |> .name
            , Accounts.login s0 "Charlon" "secret1" played |> drop |> me s0 |> .name
            )
                |> Expect.equal ( guestName, guestName )
    , test "from the empty account, logging in to an account with its own Apple id leaves the empty one as it was" <|
        \_ ->
            Accounts.register s1 "Charlon" "secret1" viaApple
                |> drop
                |> apple s1 "apple-2"
                |> Accounts.logout s1
                |> drop
                |> Accounts.login s0 "Charlon" "secret1"
                |> drop
                |> (\m -> ( me s0 m |> .name, SeqDict.size m.accounts, SeqDict.values m.accounts |> List.concatMap .sessions |> List.length ))
                |> Expect.equal ( "Charlon", 2, 1 )
    ]


-- MY GAMES AND REPLAY


{-| s0 and s1 played a ranked game to its end. -}
playedOut : BackendModel
playedOut =
    playOut 0 twoInAGame


endedGame : BackendModel -> Maybe ServerGame
endedGame model =
    SeqDict.values model.finishedGames |> List.head


{-| The same game under another id, between these two players. -}
between : PlayerKey -> PlayerKey -> Int -> ServerGame -> ServerGame
between xPlayer oPlayer number game =
    let
        seat player before =
            { before | player = player }
    in
    { game
        | id = Id (UUID.forName (String.fromInt number) UUID.dnsNamespace)
        , x = seat xPlayer game.x
        , o = seat oPlayer game.o
    }


keepAll : List ServerGame -> List GameRecord
keepAll games =
    List.foldl History.keep [] games


guest : String -> PlayerKey
guest name =
    GuestKey (Effect.Lamdera.sessionIdFromString name)


withEnded : (ServerGame -> Expect.Expectation) -> Expect.Expectation
withEnded check =
    endedGame playedOut |> Maybe.map check |> Maybe.withDefault (Expect.fail "no ended game")


historyTests : List Test
historyTests =
    let
        mine sessionId model =
            History.gamesOf (Ladder.keyOf sessionId model) model.history

        friendly =
            challenged |> Ladder.acceptChallenge s1 (codeOf challenged) |> drop |> playOut 0
    in
    [ test "a game played to its end is in both lists, each from its player's side, with the points of their profile" <|
        \_ ->
            let
                expected sessionId other =
                    let
                        me =
                            Ladder.myProfile sessionId playedOut
                    in
                    [ ( (Ladder.myProfile other playedOut).name
                      , if me.wins == 1 then
                            Won

                        else if me.losses == 1 then
                            Lost

                        else
                            Draw
                      , Just (round me.rating.value - 1500)
                      )
                    ]

                row game =
                    ( game.opponent, game.result, game.change )
            in
            ( List.map row (mine s0 playedOut), List.map row (mine s1 playedOut) )
                |> Expect.equal ( expected s0 s1, expected s1 s0 )
    , test "a friendly game is kept, without points" <|
        \_ ->
            List.map .change (mine s0 friendly)
                |> Expect.equal [ Nothing ]
    , test "an aborted game is not kept, one lost by forfeit is" <|
        \_ ->
            let
                forfeited =
                    playOut 70 twoInAGame

                leave model =
                    case theGame model of
                        Just game ->
                            Ladder.abandon s0 game.id model |> drop

                        Nothing ->
                            model
            in
            ( List.length (leave twoInAGame).history, List.map .result (mine s0 (leave forfeited)) )
                |> Expect.equal ( 0, [ Lost ] )
    , test "a game between two bots is not kept" <|
        \_ ->
            withEnded
                (\game ->
                    keepAll [ between (BotKey "bot-1") (BotKey "bot-2") 1 game ]
                        |> Expect.equal []
                )
    , test "a bot and a person look the same in the list and in the replay" <|
        \_ ->
            withEnded
                (\game ->
                    let
                        sent opponent =
                            keepAll [ between (guest "me") opponent 1 game ]
                                |> (\history ->
                                        ( History.gamesOf (guest "me") history
                                        , History.replayOf (guest "me") (between (guest "me") opponent 1 game).id history
                                        )
                                   )
                    in
                    Expect.all
                        [ \_ -> Expect.equal (sent (guest "someone")) (sent (BotKey "bot-1"))
                        , \_ -> Expect.equal 1 (List.length (Tuple.first (sent (BotKey "bot-1"))))
                        ]
                        ()
                )
    , test "a replay has every move, for its two players only; someone else's game and an unknown one get the same answer" <|
        \_ ->
            withEnded
                (\game ->
                    let
                        movesFor key gameId =
                            History.replayOf key gameId playedOut.history |> Maybe.map .moves
                    in
                    [ movesFor (GuestKey s0) game.id
                    , movesFor (GuestKey s1) game.id
                    , movesFor (guest "stranger") game.id
                    , movesFor (GuestKey s0) (between (GuestKey s0) (GuestKey s1) 1 game).id
                    ]
                        |> Expect.equal [ Just (Tuple.first friendGame), Just (Tuple.first friendGame), Nothing, Nothing ]
                )
    , test "a list holds its player's 50 newest games; an older one stays for an opponent who has fewer" <|
        \_ ->
            withEnded
                (\game ->
                    let
                        againstFriend =
                            between (guest "me") (guest "friend") 0 game

                        history =
                            keepAll (againstFriend :: List.map (\n -> between (guest "me") (BotKey "bot-1") n game) (List.range 1 51))

                        ids =
                            History.gamesOf (guest "me") history |> List.map .id
                    in
                    Expect.equal
                        ( ( List.length ids, List.head ids == Just (between (guest "me") (guest "me") 51 game).id )
                        , ( List.length (History.gamesOf (guest "friend") history), History.replayOf (guest "me") againstFriend.id history )
                        , List.length history
                        )
                        ( ( 50, True ), ( 1, Nothing ), 51 )
                )
    , test "the server keeps 5000 games at most, the oldest go" <|
        \_ ->
            withEnded
                (\game ->
                    let
                        full =
                            List.range 1 History.totalKept
                                |> List.concatMap (\n -> keepAll [ between (guest (String.fromInt n)) (BotKey "bot-1") n game ])

                        history =
                            History.keep (between (guest "me") (BotKey "bot-1") 0 game) full
                    in
                    ( List.length history
                    , List.length (History.gamesOf (guest "me") history)
                    , History.gamesOf (guest (String.fromInt History.totalKept)) history
                    )
                        |> Expect.equal ( 5000, 1, [] )
                )
    , test "a guest's games follow them into their account, and the device's next guest has none" <|
        \_ ->
            let
                registered =
                    Accounts.register s0 "Charlon" "secret1" playedOut |> drop

                loggedOut =
                    Accounts.logout s0 registered |> drop

                back =
                    loggedOut |> Accounts.login s0 "Charlon" "secret1" |> drop
            in
            List.map (mine s0 >> List.length) [ registered, loggedOut, back ]
                |> Expect.equal [ 1, 0, 1 ]
    , test "a guest who signs in to an account they already had brings their games" <|
        \_ ->
            Accounts.register s0 "Charlon" "secret1" twoConnected
                |> drop
                |> Accounts.logout s0
                |> drop
                |> bothJoin
                |> playOut 0
                |> Accounts.login s0 "Charlon" "secret1"
                |> drop
                |> mine s0
                |> List.length
                |> Expect.equal 1
    , test "the friendly games of the empty account Apple made go to the account that takes its Apple id" <|
        \_ ->
            let
                viaApple =
                    Accounts.appleChecked s0 AppleIn (Ok "apple-1") friendly |> drop

                merged =
                    Accounts.register s1 "Charlon" "secret1" { viaApple | history = History.forget (GuestKey s1) viaApple.history }
                        |> drop
                        |> Accounts.appleChecked s1 AppleIn (Ok "apple-1")
                        |> drop
            in
            ( SeqDict.size merged.accounts, List.length (mine s1 merged) )
                |> Expect.equal ( 1, 1 )
    , test "a deleted account leaves no name in its opponent's list, and the game goes when both are gone" <|
        \_ ->
            let
                accounts =
                    playedOut
                        |> Accounts.register s0 "Charlon" "secret1"
                        |> drop
                        |> Accounts.register s1 "Joueuse" "secret2"
                        |> drop

                deleted =
                    Accounts.delete s0 "secret1" accounts |> drop

                name =
                    (Ladder.myProfile s0 playedOut).name
            in
            Expect.equal
                ( ( List.map .opponent (mine s1 accounts), List.map .opponent (mine s1 deleted) )
                , List.any (\record -> List.member name [ record.x.name, record.o.name ]) deleted.history
                , ( mine s0 deleted, Accounts.delete s1 "secret2" deleted |> drop |> .history )
                )
                ( ( [ name ], [ "" ] ), False, ( [], [] ) )
    , test "the replay opens at the last position and steps to every other one" <|
        \_ ->
            withEnded
                (\game ->
                    case History.replayOf (GuestKey s0) game.id playedOut.history of
                        Just sent ->
                            let
                                total =
                                    List.length sent.moves

                                opened =
                                    History.open sent

                                steps wanted =
                                    List.foldl History.step opened wanted

                                playing =
                                    History.playPause opened

                                playedBack =
                                    List.foldl (\_ replay -> History.tick replay) playing (List.range 1 (total + 5))
                            in
                            Expect.all
                                [ \_ -> Expect.equal ( total - 1, (Tuple.second friendGame).boards ) ( opened.currentMoveIndex, opened.boards )
                                , \_ -> Expect.equal ( total - 3, List.head (List.drop (total - 3) sent.moves) ) (steps [ PreviousMove, PreviousMove ] |> (\r -> ( r.currentMoveIndex, r.lastMove )))
                                , \_ -> Expect.equal opened (steps [ PreviousMove, NextMove, NextMove ])
                                , \_ -> Expect.equal ( -1, emptyPlay.boards ) (steps [ FirstPosition, PreviousMove ] |> (\r -> ( r.currentMoveIndex, r.boards )))
                                , \_ -> Expect.equal opened (steps [ FirstPosition, LastPosition ])
                                , \_ -> Expect.equal ( -1, True ) ( playing.currentMoveIndex, playing.playing )
                                , \_ -> Expect.equal opened playedBack
                                , \_ -> Expect.equal False (History.step NextMove playing).playing
                                ]
                                ()

                        Nothing ->
                            Expect.fail "the game was not kept"
                )
    , test "how long ago, in French and in English" <|
        \_ ->
            let
                after minutes lang =
                    HistoryView.ago (I18n.translations lang) (Effect.Time.millisToPosix (t0 + minutes * 60000)) (Effect.Time.millisToPosix t0)
            in
            [ after -3 FR, after 0 FR, after 59 FR, after 61 FR, after (3 * 24 * 60) FR, after (70 * 24 * 60) EN ]
                |> Expect.equal [ "à l'instant", "à l'instant", "il y a 59 min", "il y a 1 h", "il y a 3 j", "2 mo ago" ]
    ]



-- TOURNAMENT


{-| The one of 4 December 2025, 3 h in Paris: the first after t0. -}
tournamentNumber : Int
tournamentNumber =
    490226


tournamentStart : Int
tournamentStart =
    Rules.startMs tournamentNumber


inTournamentGame : String -> FrontendModel -> Result String ()
inTournamentGame who model =
    case model.frontendGame of
        Just (OnlineGame game) ->
            if Maybe.map .number game.tournament == Just tournamentNumber && game.ending == Nothing then
                Ok ()

            else
                Err (who ++ " is in another game")

        _ ->
            Err (who ++ " is not in a game")


tournamentTests : List Test
tournamentTests =
    let
        minute =
            60000

        clock ms model =
            { model | now = Effect.Time.millisToPosix ms }

        second ms model =
            Ladder.tick (Effect.Time.millisToPosix ms) model |> drop |> Tournament.tick |> drop

        -- Every `step` ms from one instant to another
        run step from to model =
            if from > to then
                model

            else
                run step (from + step) to (second from model)

        ask op sessionId client model =
            Tournament.handle sessionId client op model |> drop

        g0 =
            GuestKey s0

        g1 =
            GuestKey s1

        view sessionId model =
            Tournament.viewFor (Ladder.keyOf sessionId model) Nothing model

        before =
            second (tournamentStart - 60 * minute) twoConnected

        started =
            second (tournamentStart + 1000) before

        together =
            started |> ask TournamentPlay s0 c0 |> ask TournamentPlay s1 c1

        -- Both play their first legal move, from that instant on
        playedFrom ms model =
            case SeqDict.values model.games |> List.filter (\game -> game.x.player == g0 || game.o.player == g0) of
                game :: _ ->
                    case firstLegal game of
                        Just next ->
                            playedFrom (ms + 1000) (Ladder.move (sessionToMove game) game.id next (clock ms model) |> drop)

                        Nothing ->
                            model

                [] ->
                    model

        rowOf key model =
            SeqDict.get key model.tournament.rows

        gamesOf key model =
            rowOf key model |> Maybe.map .games

        bots model =
            SeqDict.toList model.tournament.rows
                |> List.filter
                    (\( key, _ ) ->
                        case key of
                            BotKey _ ->
                                True

                            _ ->
                                False
                    )

        results list =
            List.foldl (Rules.after 5) (Rules.joined 0) list

        overHour =
            together |> playedFrom (tournamentStart + 2000) |> run 5000 (tournamentStart + 90000) (tournamentStart + 60 * minute)
    in
    [ test "four a day, at 3, 9, 15 and 21 h in Paris, in winter and in summer" <|
        \_ ->
            -- 15 January 2026 at 12 h UTC, 15 July 2026 at 0 h UTC
            [ 1768478400000, 1784073600000 ]
                |> List.map (\ms -> Rules.dayFrom (Rules.numberAt ms) |> List.map (\number -> number - ms // 1000 // 3600))
                |> Expect.equal [ [ 2, 8, 14, 20 ], [ 1, 7, 13, 19 ] ]
    , test "the nights when the clocks change, 3 h in Paris stays 3 h in Paris" <|
        \_ ->
            -- From 21 h on Saturday to 3 h on Sunday: 5 hours on 29 March 2026, 7 on 25 October
            [ Rules.nextOf 492980 - 492980, Rules.nextOf 498019 - 498019 ] |> Expect.equal [ 5, 7 ]
    , test "it runs for an hour, and takes no new game in its last 5 minutes" <|
        \_ ->
            [ -1, 0, 55 * minute - 1, 55 * minute, 60 * minute - 1, 60 * minute ]
                |> List.map (\ms -> ( Rules.running tournamentNumber (tournamentStart + ms), Rules.open tournamentNumber (tournamentStart + ms) ))
                |> Expect.equal [ ( False, False ), ( True, True ), ( True, True ), ( True, False ), ( True, False ), ( False, False ) ]
    , test "a win 2, a draw 1, a loss 0; two wins in a row and the next games count double, the one that ends it too" <|
        \_ ->
            results [ Won, Won, Won, Draw, Won, Lost, Draw ]
                |> (\row -> ( row.points, row.sheet, ( row.games, row.wins, row.streak ) ))
                |> Expect.equal ( 13, "22EC201", ( 7, 4, 0 ) )
    , test "a sheet shows its points and which ones were doubled" <|
        \_ ->
            Rules.sheetMarks "20EA"
                |> List.map (\mark -> ( mark.points, mark.doubled ))
                |> Expect.equal [ ( 2, False ), ( 0, False ), ( 4, True ), ( 0, True ) ]
    , test "the standings: more points, then fewer games, then the first to have them" <|
        \_ ->
            [ ( guest "a", { points = 4, games = 3, wins = 2, streak = 0, since = 1, sheet = "" } )
            , ( guest "b", { points = 4, games = 2, wins = 2, streak = 0, since = 9, sheet = "" } )
            , ( guest "c", { points = 6, games = 9, wins = 3, streak = 0, since = 9, sheet = "" } )
            , ( guest "d", { points = 4, games = 2, wins = 2, streak = 0, since = 8, sheet = "" } )
            ]
                |> SeqDict.fromList
                |> Rules.inOrder
                |> List.map Tuple.first
                |> Expect.equal (List.map guest [ "c", "d", "b", "a" ])
    , test "signing up before the start: in the list with no game, and nobody is a bot" <|
        \_ ->
            before
                |> ask TournamentJoin s0 c0
                |> run 5000 (tournamentStart - 30 * minute) (tournamentStart - 1000)
                |> (\model -> ( view s0 model |> .top |> List.map (\line -> ( line.isMe, line.games, line.ref )), model.tournament.called, List.length model.tournament.tables ))
                |> Expect.equal ( [ ( True, 0, "" ) ], True, 0 )
    , test "no game starts before it does" <|
        \_ ->
            before |> ask TournamentPlay s0 c0 |> ask TournamentPlay s1 c1 |> (\model -> ( SeqDict.size model.games, SeqDict.size model.tournament.rows )) |> Expect.equal ( 0, 0 )
    , test "nor in its last minutes: the search stops" <|
        \_ ->
            started
                |> ask TournamentPlay s0 c0
                |> second (tournamentStart + 55 * minute)
                |> ask TournamentPlay s1 c1
                |> second (tournamentStart + 55 * minute + 1000)
                |> (\model -> ( List.length model.tournament.searching, SeqDict.size model.games ))
                |> Expect.equal ( 0, 0 )
    , test "two people who search play each other, whatever their ratings" <|
        \_ ->
            let
                strong =
                    { started | guests = SeqDict.update s0 (Maybe.map (\p -> { p | rating = { value = 2400, deviation = 50, volatility = 0.06 } })) started.guests }
            in
            strong
                |> ask TournamentPlay s0 c0
                |> ask TournamentPlay s1 c1
                |> .games
                |> SeqDict.values
                |> List.map (\game -> ( List.length (List.filter (\seat -> List.member seat.player [ g0, g1 ]) [ game.x, game.o ]), game.rated, Maybe.map .number game.tournament ))
                |> Expect.equal [ ( 2, True, Just tournamentNumber ) ]
    , test "alone, a bot comes within seconds, and it is in the standings like anybody" <|
        \_ ->
            started
                |> ask TournamentPlay s0 c0
                |> run 1000 (tournamentStart + 2000) (tournamentStart + 14000)
                |> (\model ->
                        SeqDict.values model.games
                            |> List.map (\game -> List.all (\seat -> SeqDict.member seat.player model.tournament.rows) [ game.x, game.o ])
                   )
                |> Expect.equal [ True ]
    , test "blocked players never meet there" <|
        \_ ->
            let
                blocked =
                    { started | blocks = SeqDict.singleton g0 [ { ref = Ladder.refOf g1, name = "x" } ] }
                        |> ask TournamentPlay s0 c0
                        |> ask TournamentPlay s1 c1
                        |> run 1000 (tournamentStart + 2000) (tournamentStart + 14000)
            in
            SeqDict.values blocked.games
                |> List.map (\game -> List.length (List.filter (\seat -> List.member seat.player [ g0, g1 ]) [ game.x, game.o ]))
                |> Expect.equal [ 1, 1 ]
    , test "stopping the search, or leaving the app, and no game comes" <|
        \_ ->
            started
                |> ask TournamentPlay s0 c0
                |> ask TournamentStop s0 c0
                |> ask TournamentPlay s1 c1
                |> Ladder.disconnected s1 c1
                |> drop
                |> run 1000 (tournamentStart + 2000) (tournamentStart + 20000)
                |> (\model -> ( SeqDict.size model.games, List.length model.tournament.searching ))
                |> Expect.equal ( 0, 0 )
    , test "a game played to its end: 2 points and 0, its score goes with it, both ratings move" <|
        \_ ->
            let
                model =
                    together |> playedFrom (tournamentStart + 2000)
            in
            ( [ g0, g1 ] |> List.filterMap (\key -> rowOf key model) |> List.map (\row -> ( row.points, row.sheet )) |> List.sort
            , endedGame model |> Maybe.andThen .tournament |> Maybe.map (\part -> List.filterMap identity [ part.x, part.o ] |> List.map .points |> List.sort)
            , (Ladder.myProfile s0 model).rating.value /= 1500
            )
                |> Expect.equal ( [ ( 0, "0" ), ( 2, "2" ) ], Just [ 0, 2 ], True )
    , test "a game that ends after the tournament does not count, nor does an aborted one" <|
        \_ ->
            let
                late =
                    before
                        |> clock (tournamentStart + 55 * minute - 1000)
                        |> ask TournamentPlay s0 c0
                        |> ask TournamentPlay s1 c1
                        |> playedFrom (tournamentStart + 60 * minute - 5000)

                aborted =
                    SeqDict.values together.games |> List.foldl (\game model -> Ladder.abandon s0 game.id model |> drop) together
            in
            ( SeqDict.size late.finishedGames, [ gamesOf g0 late, gamesOf g1 aborted ], [ late, aborted ] |> List.filterMap endedGame |> List.filterMap .tournament |> List.map .x )
                |> Expect.equal ( 1, [ Just 0, Just 0 ], [ Nothing, Nothing ] )
    , test "bots play it from its start to its end: eleven regulars at least, 8 to 25 games each" <|
        \_ ->
            let
                model =
                    started |> run 5000 (tournamentStart + 5000) (tournamentStart + 60 * minute - 5000)

                games =
                    SeqDict.keys model.tournament.regulars |> List.filterMap (\botId -> gamesOf (BotKey botId) model)
            in
            Expect.all
                [ \_ ->
                    ( List.length games, List.all (\n -> n >= 8 && n <= 25) games, List.length (bots model) >= 11 && List.isEmpty model.tournament.tables )
                        |> Expect.equal ( 11, True, True )

                -- Their curves look like anybody's: a game lasts a while, the first one too
                , \_ ->
                    SeqDict.keys model.tournament.regulars
                        |> List.map (\botId -> (Ladder.profileOf (BotKey botId) model).curve |> List.map .at)
                        |> List.filter (\instants -> List.map2 (\later sooner -> later - sooner >= 100) instants (List.drop 1 instants) |> List.any not)
                        |> Expect.equal []
                ]
                ()
    , test "a bot at a table is playing for everybody: its friends see it, nobody is given it" <|
        \_ ->
            let
                model =
                    started |> run 1000 (tournamentStart + 2000) (tournamentStart + 60000)

                seated =
                    List.concatMap (\table -> [ table.x, table.o ]) model.tournament.tables
            in
            ( List.length seated >= 8
            , List.all (\botId -> Friends.presence (BotKey botId) model == PresencePlaying) seated
            , List.length seated == List.length (List.map identity (SeqDict.keys (SeqDict.fromList (List.map (\id -> ( id, () )) seated))))
            )
                |> Expect.equal ( True, True, True )
    , test "its games between bots leave nothing heavy behind: no kept game, no history" <|
        \_ ->
            started
                |> run 5000 (tournamentStart + 5000) (tournamentStart + 30 * minute)
                |> (\model -> ( SeqDict.size model.finishedGames, List.length model.history, List.length (List.filter (\( _, row ) -> row.games > 0) (bots model)) > 8 ))
                |> Expect.equal ( 0, 0, True )
    , test "the end: a podium of three with its medals, the place of who played, and the next tournament with nobody in it" <|
        \_ ->
            case overHour.tournament.previous of
                Just past ->
                    Expect.all
                        [ \_ -> List.map .place past.podium |> Expect.equal [ 1, 2, 3 ]
                        , \_ ->
                            List.map (\seat -> Tournament.medalsOf seat.player overHour |> (\m -> [ m.gold, m.silver, m.bronze ])) past.podium
                                |> Expect.equal [ [ 1, 0, 0 ], [ 0, 1, 0 ], [ 0, 0, 1 ] ]
                        , \_ -> List.map (\key -> SeqDict.member key past.people) [ g0, g1 ] |> Expect.equal [ True, True ]
                        , \_ -> SeqDict.size past.people |> Expect.equal 2
                        , \_ -> ( overHour.tournament.number, SeqDict.size overHour.tournament.rows, SeqDict.size overHour.tournament.regulars ) |> Expect.equal ( tournamentNumber + 6, 0, 0 )
                        , \_ -> (view s0 overHour).previous |> Maybe.andThen .me |> Maybe.map .place |> Expect.notEqual Nothing
                        ]
                        ()

                Nothing ->
                    Expect.fail "no tournament kept"
    , test "whoever signed up and never played did not take part" <|
        \_ ->
            before
                |> ask TournamentJoin s0 c0
                |> run 5000 (tournamentStart + 5000) (tournamentStart + 60 * minute)
                |> (\model -> (view s0 model).previous |> Maybe.map (\past -> ( past.me, List.length past.podium )))
                |> Expect.equal (Just ( Nothing, 3 ))
    , test "a guest who makes an account keeps their row, their place and their medals" <|
        \_ ->
            let
                medal =
                    { gold = 1, silver = 0, bronze = 0 }

                over =
                    { overHour | tournament = overHour.tournament |> (\state -> { state | medals = SeqDict.insert g0 medal state.medals }) }

                running =
                    together |> playedFrom (tournamentStart + 2000) |> Accounts.register s0 "Charlon" "secret1" |> drop

                signed =
                    over |> Accounts.register s0 "Charlon" "secret1" |> drop
            in
            ( ( gamesOf (Ladder.keyOf s0 running) running, gamesOf g0 running )
            , ( Tournament.medalsOf (Ladder.keyOf s0 signed) signed, Tournament.medalsOf g0 signed )
            , (view s0 signed).previous |> Maybe.andThen .me |> Maybe.map .place |> (/=) Nothing
            )
                |> Expect.equal ( ( Just 1, Nothing ), ( medal, { gold = 0, silver = 0, bronze = 0 } ), True )
    , test "a deleted account leaves the standings, the podium and the medals" <|
        \_ ->
            let
                account =
                    started |> Accounts.register s0 "Charlon" "secret1" |> drop

                key =
                    Ladder.keyOf s0 account

                state =
                    account.tournament

                deleted =
                    { account
                        | tournament =
                            { state
                                | rows = SeqDict.insert key (results [ Won ]) state.rows
                                , medals = SeqDict.insert key { gold = 1, silver = 0, bronze = 0 } state.medals
                                , previous = Just { number = 1, players = 1, podium = [ { player = key, place = 1, points = 2, games = 1 } ], people = SeqDict.singleton key { place = 1, points = 2 } }
                            }
                    }
                        |> Accounts.delete s0 "secret1"
                        |> drop
            in
            ( SeqDict.member key deleted.tournament.rows
            , SeqDict.member key deleted.tournament.medals
            , deleted.tournament.previous |> Maybe.map (\past -> ( List.length past.podium, SeqDict.size past.people ))
            )
                |> Expect.equal ( False, False, Just ( 0, 0 ) )
    , test "a player of the standings can be reported or blocked from there" <|
        \_ ->
            let
                other =
                    started |> run 1000 (tournamentStart + 2000) (tournamentStart + 60000)
            in
            case (view s0 other).top |> List.head of
                Just line ->
                    Ladder.block s0 line.ref True other |> drop |> Ladder.myProfile s0 |> .blocked |> List.map .name |> Expect.equal [ line.name ]

                Nothing ->
                    Expect.fail "no standings"
    , test "the notification of the start, in both languages" <|
        \_ ->
            [ FR, EN ] |> List.map (Push.tournamentNote >> .title) |> Expect.equal [ "Ton tournoi commence dans 10 minutes !", "Your tournament starts in 10 minutes!" ]
    ]
