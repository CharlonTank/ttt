module Admin exposing (view)

{-| The admin page. The backend never sends its model to anyone for now (see
Backend.RequestBackendModelToBackend), so this only shows in tests and in
`lamdera live` until the page sits behind a verified login.
-}

import Effect.Time
import Html exposing (..)
import Html.Attributes exposing (..)
import I18n exposing (Translation)
import Rating
import SeqDict
import Theme exposing (Theme)
import Types exposing (..)


view : { t : Translation, c : Theme } -> Maybe BackendModel -> Html FrontendMsg
view { c } maybeModel =
    case maybeModel of
        Just model ->
            div
                [ style "background-color" c.secondaryBackground
                , style "color" c.text
                , style "border-radius" "15px"
                , style "padding" "20px"
                , style "max-width" "900px"
                , style "width" "95%"
                , style "font-family" "monospace"
                , style "font-size" "12px"
                , style "max-height" "90vh"
                , style "overflow" "auto"
                ]
                [ h2 [] [ text "Admin" ]
                , p []
                    [ text
                        (String.fromInt (SeqDict.size model.accounts)
                            ++ " accounts, "
                            ++ String.fromInt (SeqDict.size model.guests)
                            ++ " guests, "
                            ++ String.fromInt (SeqDict.size model.bots)
                            ++ " bots, "
                            ++ String.fromInt (SeqDict.size model.connections)
                            ++ " sessions connected, "
                            ++ String.fromInt (List.length model.queue)
                            ++ " waiting"
                        )
                    ]
                , h3 [] [ text "Live games" ]
                , table [] (List.map viewGame (SeqDict.values model.games))
                , h3 [] [ text "Finished games (24 h)" ]
                , table [] (List.map viewGame (SeqDict.values model.finishedGames))
                , h3 [] [ text "Accounts" ]
                , table []
                    (SeqDict.values model.accounts
                        |> List.sortBy (\account -> -account.profile.rating.value)
                        |> List.map (\account -> viewProfile account.profile)
                    )
                ]

        Nothing ->
            div [ style "color" c.text ] [ text "Admin: not available" ]


viewGame : ServerGame -> Html msg
viewGame game =
    tr []
        [ td [] [ text (game.x.name ++ " (" ++ Rating.label game.x.ratingBefore ++ ")") ]
        , td [] [ text "vs" ]
        , td [] [ text (game.o.name ++ " (" ++ Rating.label game.o.ratingBefore ++ ")") ]
        , td [] [ text (String.fromInt (List.length game.moveHistory) ++ " moves") ]
        , td []
            [ text
                (case game.ending of
                    Just ending ->
                        case ending.winner of
                            Just X ->
                                "X won"

                            Just O ->
                                "O won"

                            Nothing ->
                                "draw"

                    Nothing ->
                        "playing"
                )
            ]
        ]


viewProfile : PlayerProfile -> Html msg
viewProfile profile =
    tr []
        [ td [] [ text profile.name ]
        , td [] [ text (Rating.label profile.rating) ]
        , td [] [ text (String.fromInt profile.games ++ " games") ]
        , td [] [ text (String.fromInt (Effect.Time.posixToMillis profile.lastSeen)) ]
        ]
