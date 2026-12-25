module Levels exposing (day, gain, levelOf, pastGame, progress, startOf)

{-| Experience and levels, as in Tamalou (its docs/SPEC.md 7.24): every online game played to its end gives some, won
or lost, so a lost game still brings something. It only grows; the level is read from it. The ladder's own measure of
strength stays the rating (Rating).
-}

import Types exposing (GameResult(..))


{-| What a game gives: 20 for playing it to the end, 20 more for a win (10 for a draw), 3 for each small board I won,
25 for the first game of the day.
-}
gain : { result : GameResult, smallBoards : Int, firstToday : Bool } -> Int
gain { result, smallBoards, firstToday } =
    20
        + (case result of
            Won ->
                20

            Draw ->
                10

            Lost ->
                0
          )
        + 3
        * smallBoards
        + (if firstToday then
            25

           else
            0
          )


{-| The games from before levels, each worth about what one gives.
-}
pastGame : Int
pastGame =
    40


{-| Where a level starts: from level n to the next takes 100 + 20 (n - 1).
-}
startOf : Int -> Int
startOf level =
    100 * (level - 1) + 10 * (level - 1) * (level - 2)


levelOf : Int -> Int
levelOf xp =
    let
        climb level =
            if xp >= startOf (level + 1) then
                climb (level + 1)

            else
                level
    in
    climb 1


{-| How far into my level, and how much it takes to the next.
-}
progress : Int -> { level : Int, done : Int, needed : Int }
progress xp =
    let
        level =
            levelOf xp
    in
    { level = level, done = xp - startOf level, needed = startOf (level + 1) - startOf level }


{-| The day an instant (ms) falls on, turning at midnight in Paris in winter.
-}
day : Int -> Int
day ms =
    (ms + 3600000) // 86400000
