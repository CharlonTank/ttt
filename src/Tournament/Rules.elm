module Tournament.Rules exposing
    ( after
    , callBeforeMs
    , closing
    , dayFrom
    , endMs
    , finished
    , hourMs
    , init
    , inOrder
    , joined
    , nextOf
    , numberAt
    , onFire
    , open
    , parisOffsetHours
    , players
    , playsNow
    , running
    , score
    , sheetMarks
    , startMs
    , stopMs
    )

{-| The rules of the tournament, as in Tamalou (its docs/SPEC.md 7.20), itself after Lichess: an arena of an hour,
four times a day, at 3, 9, 15 and 21 h in Paris, summer time included. One plays as many games as one likes; a win is
worth 2 points, a draw 1, a loss nothing; two wins in a row light the fire, and every game after them counts double
until one that is not a win.

Pure, and without a clock: the instants are Unix milliseconds given by the caller. The server and the app share it.
Tournament n is the clock hour that starts at n Unix hours.

-}

import SeqDict exposing (SeqDict)
import Types exposing (..)



-- WHEN


hourMs : Int
hourMs =
    3600 * 1000


{-| A tournament every 6 hours, the first of the day at 3 h in Paris: 21 h there, in New York and in Bangkok are three
of the four.
-}
everyHours : Int
everyHours =
    6


firstHour : Int
firstHour =
    3


{-| No new game in the last 5 minutes: a game that ends after the tournament does not count. A game takes about 50
moves (59 played at random, 44 when both take and block small boards), 30 seconds at most for each: at the 5 or 6
seconds a move people take, that is 4 to 5 minutes, and less against a bot.
-}
stopBeforeMs : Int
stopBeforeMs =
    5 * 60 * 1000


{-| Those who signed up are told this long before it starts.
-}
callBeforeMs : Int
callBeforeMs =
    10 * 60 * 1000


{-| The tournament running at that instant, else the next one.
-}
numberAt : Int -> Int
numberAt ms =
    firstFrom (floorDiv ms hourMs)


firstFrom : Int -> Int
firstFrom hour =
    if modBy everyHours (hour + parisOffsetHours (startMs hour) - firstHour) == 0 then
        hour

    else
        firstFrom (hour + 1)


nextOf : Int -> Int
nextOf number =
    firstFrom (number + 1)


{-| Four tournaments, this one first: a day of them.
-}
dayFrom : Int -> List Int
dayFrom number =
    let
        second =
            nextOf number

        third =
            nextOf second
    in
    [ number, second, third, nextOf third ]


startMs : Int -> Int
startMs number =
    number * hourMs


endMs : Int -> Int
endMs number =
    (number + 1) * hourMs


stopMs : Int -> Int
stopMs number =
    endMs number - stopBeforeMs


running : Int -> Int -> Bool
running number ms =
    ms >= startMs number && ms < endMs number


{-| May a game of it start?
-}
open : Int -> Int -> Bool
open number ms =
    ms >= startMs number && ms < stopMs number


{-| Its last minutes.
-}
closing : Int -> Int -> Bool
closing number ms =
    ms >= stopMs number && ms < endMs number


{-| 2 in summer, 1 in winter: summer time runs from the last Sunday of March to the last Sunday of October, at 1 h UTC.
-}
parisOffsetHours : Int -> Int
parisOffsetHours ms =
    let
        year =
            yearOf (floorDiv ms (24 * hourMs))
    in
    if ms >= lastSundayAt1 (dayNumber year 3 31) && ms < lastSundayAt1 (dayNumber year 10 31) then
        2

    else
        1


{-| The last Sunday of a month, from the number of its last day (days since 1970, a Thursday).
-}
lastSundayAt1 : Int -> Int
lastSundayAt1 lastDay =
    (lastDay - modBy 7 (lastDay + 4)) * 24 * hourMs + hourMs


{-| Days since 1970 of a date (Howard Hinnant's days_from_civil).
-}
dayNumber : Int -> Int -> Int -> Int
dayNumber year month day =
    let
        y =
            if month <= 2 then
                year - 1

            else
                year

        era =
            floorDiv y 400

        yearOfEra =
            y - era * 400

        dayOfYear =
            (153 * modBy 12 (month + 9) + 2) // 5 + day - 1
    in
    era * 146097 + yearOfEra * 365 + yearOfEra // 4 - yearOfEra // 100 + dayOfYear - 719468


yearOf : Int -> Int
yearOf day =
    let
        guess =
            1970 + floorDiv day 366

        climb year =
            if dayNumber (year + 1) 1 1 <= day then
                climb (year + 1)

            else
                year
    in
    climb guess


{-| `//` works on 32 bits: milliseconds need more.
-}
floorDiv : Int -> Int -> Int
floorDiv a b =
    floor (toFloat a / toFloat b)



-- POINTS


joined : Int -> TournamentRow
joined ms =
    { points = 0, games = 0, wins = 0, streak = 0, since = ms, sheet = "" }


onFire : TournamentRow -> Bool
onFire row =
    row.streak >= 2


score : GameResult -> TournamentRow -> TournamentScore
score result row =
    let
        base =
            case result of
                Won ->
                    2

                Draw ->
                    1

                Lost ->
                    0
    in
    { doubled = onFire row
    , points =
        if onFire row then
            2 * base

        else
            base
    }


{-| The row once a game ended at that instant.
-}
after : Int -> GameResult -> TournamentRow -> TournamentRow
after ms result row =
    let
        gained =
            score result row

        won =
            result == Won
    in
    { points = row.points + gained.points
    , games = row.games + 1
    , wins =
        if won then
            row.wins + 1

        else
            row.wins
    , streak =
        if won then
            row.streak + 1

        else
            0
    , since =
        if gained.points > 0 then
            ms

        else
            row.since
    , sheet =
        String.right sheetMax
            (row.sheet
                ++ String.fromChar
                    (Char.fromCode
                        (gained.points
                            + (if gained.doubled then
                                65

                               else
                                48
                              )
                        )
                    )
            )
    }


sheetMax : Int
sheetMax =
    40


{-| A sheet's games as shown: its points, and whether they were doubled.
-}
sheetMarks : String -> List TournamentScore
sheetMarks sheet =
    String.toList sheet
        |> List.map
            (\char ->
                let
                    code =
                        Char.toCode char
                in
                if code >= 65 then
                    { points = code - 65, doubled = True }

                else
                    { points = code - 48, doubled = False }
            )


{-| The standings: more points, then fewer games, then the one who had them first.
-}
inOrder : SeqDict PlayerKey TournamentRow -> List ( PlayerKey, TournamentRow )
inOrder rows =
    SeqDict.toList rows |> List.sortBy (\( _, row ) -> ( -row.points, row.games, row.since ))



-- THE SERVER'S STATE


init : TournamentState
init =
    { number = 0
    , rows = SeqDict.empty
    , called = False
    , searching = []
    , regulars = SeqDict.empty
    , tables = []
    , previous = Nothing
    , medals = SeqDict.empty
    }


{-| Everybody the tournament's page can show: the standings and the last podium.
-}
players : TournamentState -> List PlayerKey
players state =
    SeqDict.keys state.rows
        ++ (state.previous |> Maybe.map (.podium >> List.map .player) |> Maybe.withDefault [])


{-| Two bots are playing each other: they are busy for everybody.
-}
playsNow : PlayerKey -> TournamentState -> Bool
playsNow key state =
    case key of
        BotKey botId ->
            List.any (\table -> table.x == botId || table.o == botId) state.tables

        _ ->
            False


{-| A game is over (Ladder.finish): what it scored for both, when it is a tournament's and it counts. It does not when
it was aborted, nor when it ended after its tournament, as on Lichess.
-}
finished : Int -> Maybe PlayerSide -> EndReason -> ServerGame -> TournamentState -> ( Maybe TournamentGame, TournamentState )
finished ms winner reason game state =
    case game.tournament of
        Nothing ->
            ( Nothing, state )

        Just part ->
            if part.number /= state.number || not (running part.number ms) || reason == ByAbort then
                ( Just part, state )

            else
                let
                    rowOf seat =
                        SeqDict.get seat.player state.rows |> Maybe.withDefault (joined ms)

                    resultOf side =
                        case winner of
                            Nothing ->
                                Draw

                            Just w ->
                                if w == side then
                                    Won

                                else
                                    Lost
                in
                ( Just
                    { part
                        | x = Just (score (resultOf X) (rowOf game.x))
                        , o = Just (score (resultOf O) (rowOf game.o))
                    }
                , { state
                    | rows =
                        state.rows
                            |> SeqDict.insert game.x.player (after ms (resultOf X) (rowOf game.x))
                            |> SeqDict.insert game.o.player (after ms (resultOf O) (rowOf game.o))
                  }
                )
