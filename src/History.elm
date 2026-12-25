module History exposing
    ( against
    , emptyPlay
    , forget
    , frozen
    , gamesOf
    , gamesPerPlayer
    , goTo
    , keep
    , open
    , playPause
    , rekey
    , replayOf
    , step
    , tick
    , totalKept
    )

{-| "My games" and the replay (as in Tamalou): the online games that ended,
kept by the server for the players who played them.

  - keep: a game enters when it ends (Ladder.finish), except an aborted one and
    a game between two bots. A player's list holds their 50 newest games; a
    record goes when it is in nobody's list any more, and at most 5000 are kept.
  - gamesOf, replayOf: what a player may see, by their key: their own games
    only. What is sent names the opponent by the pseudo of that day and nothing
    else, so nothing tells a bot from a person.
  - rekey: a guest who becomes (or signs in to) an account keeps their games.
  - forget: a deleted account leaves its opponents' lists as "Deleted player".

The rest is the replay itself, on the player's screen: `open` a game at its
last position, then `step` and `playPause`.

-}

import GameLogic
import Id exposing (GameId, Id)
import List.Extra
import Types exposing (..)


gamesPerPlayer : Int
gamesPerPlayer =
    50


totalKept : Int
totalKept =
    5000



-- THE SERVER'S RECORDS


keep : ServerGame -> List GameRecord -> List GameRecord
keep game history =
    case game.ending of
        Just ending ->
            if ending.reason == ByAbort || (isBot game.x.player && isBot game.o.player) then
                history

            else
                recordOf game ending
                    :: history
                    |> trim game.x.player
                    |> trim game.o.player
                    |> List.take totalKept

        Nothing ->
            history


recordOf : ServerGame -> BackendEnding -> GameRecord
recordOf game ending =
    let
        seat before after =
            { player = before.player
            , name = before.name
            , rating = before.ratingBefore

            -- As the result window counts it
            , change = round after.value - round before.ratingBefore.value
            , listed = not (isBot before.player)
            }
    in
    { id = game.id
    , endedAt = ending.at
    , x = seat game.x ending.xAfter
    , o = seat game.o ending.oAfter
    , rated = game.rated
    , winner = ending.winner
    , reason = ending.reason
    , moves = encodeMoves game.moveHistory
    }


isBot : PlayerKey -> Bool
isBot key =
    case key of
        BotKey _ ->
            True

        _ ->
            False


encodeMoves : List Move -> String
encodeMoves moves =
    moves
        |> List.map (\move -> String.fromInt move.boardIndex ++ String.fromInt move.cellIndex)
        |> String.concat


decodeMoves : String -> List Move
decodeMoves moves =
    String.toList moves
        |> List.map (\digit -> Char.toCode digit - Char.toCode '0')
        |> List.Extra.groupsOf 2
        |> List.filterMap
            (\pair ->
                case pair of
                    [ boardIndex, cellIndex ] ->
                        Just { boardIndex = boardIndex, cellIndex = cellIndex }

                    _ ->
                        Nothing
            )


updateSeats : PlayerKey -> (RecordSeat -> RecordSeat) -> GameRecord -> GameRecord
updateSeats key change record =
    let
        updated seat =
            if seat.player == key then
                change seat

            else
                seat
    in
    { record | x = updated record.x, o = updated record.o }


{-| The record, unless no player has it in their list any more.
-}
unlessUnlisted : GameRecord -> Maybe GameRecord
unlessUnlisted record =
    if record.x.listed || record.o.listed then
        Just record

    else
        Nothing


isInListOf : PlayerKey -> GameRecord -> Bool
isInListOf key record =
    (record.x.listed && record.x.player == key) || (record.o.listed && record.o.player == key)


{-| Beyond their 50 newest games, the player's games leave their list.
-}
trim : PlayerKey -> List GameRecord -> List GameRecord
trim key history =
    List.foldl
        (\record ( count, kept ) ->
            if not (isInListOf key record) then
                ( count, record :: kept )

            else if count < gamesPerPlayer then
                ( count + 1, record :: kept )

            else
                case updateSeats key (\seat -> { seat | listed = False }) record |> unlessUnlisted of
                    Just others ->
                        ( count, others :: kept )

                    Nothing ->
                        ( count, kept )
        )
        ( 0, [] )
        history
        |> Tuple.second
        |> List.reverse


rekey : PlayerKey -> PlayerKey -> List GameRecord -> List GameRecord
rekey from to history =
    history
        |> List.map (updateSeats from (\seat -> { seat | player = to }))
        |> trim to


forget : PlayerKey -> List GameRecord -> List GameRecord
forget key history =
    List.filterMap (updateSeats key (\seat -> { seat | name = "", listed = False }) >> unlessUnlisted) history



-- WHAT A PLAYER MAY SEE


{-| A record from the player's side, if it is in their list.
-}
seenBy : PlayerKey -> GameRecord -> Maybe { side : PlayerSide, me : RecordSeat, opponent : RecordSeat }
seenBy key record =
    if record.x.listed && record.x.player == key then
        Just { side = X, me = record.x, opponent = record.o }

    else if record.o.listed && record.o.player == key then
        Just { side = O, me = record.o, opponent = record.x }

    else
        Nothing


resultFor : PlayerSide -> GameRecord -> GameResult
resultFor side record =
    case record.winner of
        Just winner ->
            if winner == side then
                Won

            else
                Lost

        Nothing ->
            Draw


changeFor : RecordSeat -> GameRecord -> Maybe Int
changeFor seat record =
    if record.rated then
        Just seat.change

    else
        Nothing


{-| The player's games, newest first.
-}
gamesOf : PlayerKey -> List GameRecord -> List GameSummary
gamesOf key history =
    List.filterMap
        (\record ->
            seenBy key record
                |> Maybe.map
                    (\{ side, me, opponent } ->
                        { id = record.id
                        , opponent = opponent.name
                        , result = resultFor side record
                        , change = changeFor me record
                        , endedAt = record.endedAt
                        }
                    )
        )
        history


{-| The player's kept games against this opponent, from their side.
-}
against : PlayerKey -> PlayerKey -> List GameRecord -> Against
against key other history =
    List.foldl
        (\record count ->
            case seenBy key record of
                Just { side, opponent } ->
                    if opponent.player /= other then
                        count

                    else
                        case resultFor side record of
                            Won ->
                                { count | wins = count.wins + 1 }

                            Draw ->
                                { count | draws = count.draws + 1 }

                            Lost ->
                                { count | losses = count.losses + 1 }

                Nothing ->
                    count
        )
        { wins = 0, draws = 0, losses = 0 }
        history


{-| Nothing when the game isn't kept, or isn't this player's.
-}
replayOf : PlayerKey -> Id GameId -> List GameRecord -> Maybe ReplayGame
replayOf key gameId history =
    List.Extra.find (\record -> record.id == gameId) history
        |> Maybe.andThen
            (\record ->
                seenBy key record
                    |> Maybe.map
                        (\{ side, me, opponent } ->
                            { id = record.id
                            , me = { name = me.name, rating = me.rating, ref = "" }
                            , opponent = { name = opponent.name, rating = opponent.rating, ref = "" }
                            , selfSide = side
                            , result = resultFor side record
                            , reason = record.reason
                            , change = changeFor me record
                            , moves = decodeMoves record.moves
                            }
                        )
            )



-- THE REPLAY


emptyPlay : Play
emptyPlay =
    { boards = List.repeat 9 GameLogic.emptySmallBoard
    , currentPlayer = X
    , winner = Nothing
    , gameResult = Nothing
    , activeBoard = Nothing
    , lastMove = Nothing
    }


{-| At the last position: how the game ended shows at once, and "play" starts
over from the empty board.
-}
open : ReplayGame -> Replay
open game =
    { game = game
    , playing = False
    , boards = emptyPlay.boards
    , currentPlayer = emptyPlay.currentPlayer
    , selfSide = game.selfSide
    , winner = Nothing
    , gameResult = Nothing
    , activeBoard = Nothing
    , lastMove = Nothing
    , moveHistory = game.moves
    , currentMoveIndex = -1
    }
        |> step LastPosition


lastIndex : Replay -> Int
lastIndex replay =
    List.length replay.moveHistory - 1


{-| The position after the move at `wanted` (-1: the empty board). Playing
stops at the last one.
-}
goTo : Int -> Replay -> Replay
goTo wanted replay =
    let
        index =
            clamp -1 (lastIndex replay) wanted

        play =
            List.take (index + 1) replay.moveHistory
                |> List.foldl (\move board -> GameLogic.makeMove board move board.currentPlayer) emptyPlay
    in
    { replay
        | boards = play.boards
        , currentPlayer = play.currentPlayer
        , winner = play.winner
        , gameResult = play.gameResult
        , activeBoard =
            if index == lastIndex replay then
                -- The game is over: no small board is next, even after a forfeit
                Just -1

            else
                play.activeBoard
        , lastMove = play.lastMove
        , currentMoveIndex = index
        , playing = replay.playing && index < lastIndex replay
    }


{-| A step by hand pauses.
-}
step : ReplayStep -> Replay -> Replay
step wanted replay =
    goTo
        (case wanted of
            FirstPosition ->
                -1

            PreviousMove ->
                replay.currentMoveIndex - 1

            NextMove ->
                replay.currentMoveIndex + 1

            LastPosition ->
                lastIndex replay
        )
        { replay | playing = False }


{-| From the last position, playing starts over.
-}
playPause : Replay -> Replay
playPause replay =
    if replay.playing then
        { replay | playing = False }

    else if replay.currentMoveIndex >= lastIndex replay then
        goTo -1 { replay | playing = True }

    else
        { replay | playing = True }


{-| One more move while playing.
-}
tick : Replay -> Replay
tick replay =
    if replay.playing then
        goTo (replay.currentMoveIndex + 1) replay

    else
        replay


{-| For the board's view: behind the last move, as when looking back during a
game, so nothing blinks and no cell can be tapped, at the last position too.
-}
frozen : Replay -> Replay
frozen replay =
    { replay | currentMoveIndex = -2 }
