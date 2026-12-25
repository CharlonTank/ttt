module Achievements exposing (all, fromGame, fromProfile)

{-| The Game Center achievements of the iPhone app, as in Tamalou (Charles, 25/12/2026: « Lots of features that are
in tamalou are not in morpion »). Pure: told my profile, or a game that just ended here, it answers which ones that
earned and how far (0 to 100). elm-pkg-js/native.js keeps the best of each on the device and hands Game Center what it
does not have yet; every other platform ignores it. Their texts, points and images:
capacitor/store/achievements/achievements.json. An id never changes.
-}

import GameLogic
import Rating exposing (Tier(..))
import Types exposing (..)


all : List String
all =
    [ "first_game"
    , "first_win"
    , "wins_10"
    , "wins_50"
    , "wins_100"
    , "tier_gold"
    , "tier_platinum"
    , "tier_diamond"
    , "tier_master"
    , "bot_hard"
    , "bot_elite"
    , "clean_win"
    , "comeback"
    ]


{-| What the server counted: rated games only.
-}
fromProfile : MyProfile -> List ( String, Int )
fromProfile me =
    let
        wins goal =
            ( "wins_" ++ String.fromInt goal, min 100 (me.wins * 100 // goal) )

        tiers =
            case Rating.tierFor me.rating of
                Master ->
                    [ "tier_gold", "tier_platinum", "tier_diamond", "tier_master" ]

                Diamond ->
                    [ "tier_gold", "tier_platinum", "tier_diamond" ]

                Platinum ->
                    [ "tier_gold", "tier_platinum" ]

                Gold ->
                    [ "tier_gold" ]

                _ ->
                    []
    in
    (( "first_game", progress (me.games > 0) )
        :: ( "first_win", progress (me.wins > 0) )
        :: List.map wins [ 10, 50, 100 ]
        ++ List.map (\id -> ( id, 100 )) tiers
    )
        |> List.filter (\( _, percent ) -> percent > 0)


progress : Bool -> Int
progress done =
    if done then
        100

    else
        0


{-| A game that just ended on this device. Two people on one phone: nobody knows who won, only the first game counts.
A win by forfeit or on time is a win, but proves nothing about the board.
-}
fromGame : FrontendGame -> List ( String, Int )
fromGame frontendGame =
    List.map (\id -> ( id, 100 )) <|
        case frontendGame of
            OnlineGame game ->
                case game.ending of
                    Just ending ->
                        if ending.reason == ByAbort then
                            []

                        else
                            "first_game"
                                :: (if ending.result == Won then
                                        "first_win"
                                            :: (if ending.reason == ByBoard then
                                                    feats game.selfSide game.boards

                                                else
                                                    []
                                               )

                                    else
                                        []
                                   )

                    Nothing ->
                        []

            OfflineGame game ->
                if game.winner == Nothing && not (GameLogic.isBigBoardComplete game.boards) then
                    []

                else
                    case ( game.opponent, game.gameResult ) of
                        ( BotOpponent Hard, Just Won ) ->
                            [ "first_game", "bot_hard" ]

                        ( BotOpponent Elite, Just Won ) ->
                            [ "first_game", "bot_hard", "bot_elite" ]

                        _ ->
                            [ "first_game" ]


{-| Won without giving up one small board, or with fewer of them than the opponent.
-}
feats : PlayerSide -> List SmallBoard -> List String
feats mySide boards =
    let
        wonBy side =
            List.length (List.filter (\board -> board.winner == Just side) boards)

        theirs =
            wonBy (GameLogic.nextPlayer mySide)
    in
    if theirs == 0 then
        [ "clean_win" ]

    else if theirs > wonBy mySide then
        [ "comeback" ]

    else
        []
