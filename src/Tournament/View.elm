module Tournament.View exposing (askUtcOffset, asked, backButton, follow, homeButton, init, invitation, navigate, notice, page, received, resultPoints, resultPrimary)

{-| The tournament in the app: its page, the home screen's button, what the result window says after one of its games,
and what happens by itself (the next game's search, the standings asked again while one looks). The rules and the
clock are in Tournament.Rules, the server's side in Tournament.
-}

import Audio exposing (Sound(..))
import Effect.Browser.Dom as Dom
import Effect.Browser.Navigation as Nav
import Effect.Command as Command exposing (Command, FrontendOnly)
import Effect.Lamdera
import Effect.Task
import Effect.Time
import Html exposing (..)
import Html.Attributes exposing (style)
import Html.Events exposing (onClick)
import I18n exposing (Translation)
import Palette.Button as Button
import Palette.Container as Container
import Palette.Typography as T
import Rating
import Tournament.Rules as Rules
import Types exposing (..)


type alias Cmd =
    Command FrontendOnly ToBackend FrontendMsg


init : TournamentPage
init =
    { view = Nothing, gap = 0, utcOffset = 0, nextAt = Nothing, notice = Nothing }


{-| This device's time zone, for the hours of the day.
-}
askUtcOffset : Cmd
askUtcOffset =
    Effect.Task.map2
        (\zone now ->
            let
                minutes z =
                    60 * Effect.Time.toHour z now + Effect.Time.toMinute z now

                ahead =
                    modBy 1440 (minutes zone - minutes Effect.Time.utc)
            in
            -- From UTC-10 to UTC+14
            if ahead > 14 * 60 then
                ahead - 1440

            else
                ahead
        )
        Effect.Time.here
        Effect.Time.now
        |> Effect.Task.perform GotUtcOffset


{-| The next game's search starts by itself this long after a tournament's game (Tamalou's TOURNEY_AUTO_S).
-}
nextAfterMs : Int
nextAfterMs =
    10000


{-| A ranked game's result window offers the next tournament from this long before it starts (Tamalou's TOURNEY_SOON_MS).
-}
offeredBeforeMs : Int
offeredBeforeMs =
    30 * 60 * 1000


noticeMs : Int
noticeMs =
    12000


nowMs : FrontendModel -> Int
nowMs model =
    Effect.Time.posixToMillis model.now


{-| The server's clock: a device's own may be wrong by minutes.
-}
serverNow : FrontendModel -> Int
serverNow model =
    nowMs model + model.tournament.gap


setPage : (TournamentPage -> TournamentPage) -> FrontendModel -> FrontendModel
setPage change model =
    { model | tournament = change model.tournament }



-- WHAT HAPPENS


navigate : FrontendModel -> ( FrontendModel, Cmd )
navigate model =
    ( { model | route = TournamentRoute } |> setPage (\p -> { p | nextAt = Nothing, notice = Nothing })
    , Command.batch [ Nav.pushUrl model.key "/tournament", Audio.playSound ButtonClickSound ]
    )


asked : TournamentOp -> FrontendModel -> ( FrontendModel, Cmd )
asked op model =
    let
        searching on =
            setPage (\p -> { p | view = Maybe.map (\view -> { view | searching = on }) p.view })
    in
    case op of
        TournamentPlay ->
            searchAgain model |> Tuple.mapSecond (\cmd -> Command.batch [ cmd, Audio.playSound ButtonClickSound ])

        TournamentStop ->
            ( searching False model, ask op )

        TournamentJoin ->
            ( model, Command.batch [ ask op, Audio.playSound ButtonClickSound ] )

        TournamentInfo ->
            ( model, ask op )


ask : TournamentOp -> Cmd
ask op =
    Effect.Lamdera.sendToBackend (TournamentToBackend op)


{-| The search is on the tournament's page: a finished game's window closes.
-}
searchAgain : FrontendModel -> ( FrontendModel, Cmd )
searchAgain model =
    ( { model
        | route = TournamentRoute
        , inMatchmaking = False
        , frontendGame =
            if model.route == TournamentRoute then
                model.frontendGame

            else
                Nothing
      }
        |> setPage (\p -> { p | nextAt = Nothing, view = Maybe.map (\view -> { view | searching = True }) p.view })
    , Command.batch
        [ ask TournamentPlay
        , if model.route == TournamentRoute then
            Command.none

          else
            Nav.pushUrl model.key "/tournament"
        ]
    )


received : TournamentView -> FrontendModel -> FrontendModel
received view model =
    setPage
        (\p ->
            { p
                | view = Just view
                , gap =
                    if nowMs model == 0 then
                        -- The server answered before this device's clock was read
                        0

                    else
                        view.now - nowMs model
                , notice =
                    case view.notice of
                        Just what ->
                            Just { what = what, until = nowMs model + noticeMs }

                        Nothing ->
                            p.notice
            }
        )
        model


{-| After any message: a tournament's game that just ended brings the next one ten seconds later, unless the player
looks at something else or let their clock run out (they may be gone); leaving the page stops the search; the
standings are asked again every ten seconds while they show, and as soon as another tournament takes their place.
-}
follow : FrontendModel -> ( FrontendModel, Cmd ) -> ( FrontendModel, Cmd )
follow before ( after, command ) =
    let
        ( model, cmd ) =
            case ( liveGame before, endedGame after ) of
                ( Just live, Just ( game, ending ) ) ->
                    if live.id == game.id then
                        ( if goesOn after game && not (ending.reason == ByTimeout && ending.result == Lost) then
                            setPage (\p -> { p | nextAt = Just (nowMs after + nextAfterMs) }) after

                          else
                            after
                        , ask TournamentInfo
                        )

                    else
                        ( after, Command.none )

                _ ->
                    ( after, Command.none )

        looksElsewhere =
            model.route /= GameRoute OnlineGameMode || endedGame model == Nothing || model.playerCard /= Nothing || model.feedback /= Nothing || model.rulesModalVisible

        ( model2, cmd2 ) =
            case model.tournament.nextAt of
                Just at ->
                    if looksElsewhere then
                        ( setPage (\p -> { p | nextAt = Nothing }) model, Command.none )

                    else if nowMs model > at + 5000 then
                        -- The app slept meanwhile: the player comes back, they choose
                        ( setPage (\p -> { p | nextAt = Nothing }) model, Command.none )

                    else if nowMs model >= at then
                        searchAgain model

                    else
                        ( model, Command.none )

                Nothing ->
                    ( model, Command.none )

        ( model3, cmd3 ) =
            if model2.route == GameRoute OnlineGameMode && isSearching model2 then
                -- The game it was looking for
                ( setPage (\p -> { p | view = Maybe.map (\view -> { view | searching = False }) p.view }) model2, Command.none )

            else if before.route == TournamentRoute && model2.route /= TournamentRoute && isSearching model2 then
                asked TournamentStop model2

            else if model2.route == TournamentRoute && before.now /= model2.now && (modBy 10 (nowMs model2 // 1000) == 0 || isStale model2) then
                ( model2, ask TournamentInfo )

            else
                ( model2, Command.none )

        model4 =
            case model3.tournament.notice of
                Just { until } ->
                    if nowMs model3 >= until then
                        setPage (\p -> { p | notice = Nothing }) model3

                    else
                        model3

                Nothing ->
                    model3
    in
    ( model4, Command.batch [ command, cmd, cmd2, cmd3 ] )


{-| Another tournament began or ended since the server's last answer.
-}
isStale : FrontendModel -> Bool
isStale model =
    model.tournament.view |> Maybe.map (\view -> view.number /= Rules.numberAt (serverNow model)) |> Maybe.withDefault False


isSearching : FrontendModel -> Bool
isSearching model =
    model.tournament.view |> Maybe.map .searching |> Maybe.withDefault False


liveGame : FrontendModel -> Maybe FrontendOnlineGame
liveGame model =
    case model.frontendGame of
        Just (OnlineGame game) ->
            if game.ending == Nothing && game.tournament /= Nothing then
                Just game

            else
                Nothing

        _ ->
            Nothing


endedGame : FrontendModel -> Maybe ( FrontendOnlineGame, GameEnding )
endedGame model =
    case model.frontendGame of
        Just (OnlineGame game) ->
            if game.tournament == Nothing then
                Nothing

            else
                Maybe.map (Tuple.pair game) game.ending

        _ ->
            Nothing


{-| Its tournament still takes new games.
-}
goesOn : FrontendModel -> FrontendOnlineGame -> Bool
goesOn model game =
    game.tournament |> Maybe.map (\mark -> Rules.open mark.number (serverNow model)) |> Maybe.withDefault False



-- WORDS


hourOf : Translation -> FrontendModel -> Int -> String
hourOf t model number =
    let
        minutes =
            modBy 1440 (60 * number + model.tournament.utcOffset)
    in
    t.tournamentHour (minutes // 60) (modBy 60 minutes)


capital : String -> String
capital words =
    String.toUpper (String.left 1 words) ++ String.dropLeft 1 words


{-| Whole minutes before that instant, at least 1.
-}
minutesTo : FrontendModel -> Int -> Int
minutesTo model at =
    max 1 (ceiling (toFloat (at - serverNow model) / 60000))


endsIn : Translation -> FrontendModel -> Int -> String
endsIn t model number =
    t.tournamentEndsIn (minutesTo model (Rules.endMs number))


startsIn : Translation -> FrontendModel -> Int -> String
startsIn t model number =
    t.tournamentStartsIn (minutesTo model (Rules.startMs number))



-- HOME


homeButton : UserConfig -> FrontendModel -> Html FrontendMsg
homeButton ({ t } as userConfig) model =
    let
        number =
            Rules.numberAt (serverNow model)

        isRunning =
            Rules.running number (serverNow model)
    in
    button
        (Button.secondary userConfig
            ++ [ style "margin" "10px 0"
               , style "width" "100%"
               , style "max-width" "300px"
               , style "line-height" "1.4"
               , style "padding" "12px 6px"
               , style "font-size" "clamp(10px, 2.9vw, 12px)"
               , style "letter-spacing" "0"
               , onClick NavigateToTournament
               , Dom.idToAttribute (Dom.id "tournament")
               ]
            ++ (if isRunning then
                    [ style "background-color" gold ]

                else
                    []
               )
        )
        [ text
            ("🏆 "
                ++ (if isRunning then
                        t.tournament ++ " · " ++ endsIn t model number

                    else if minutesTo model (Rules.startMs number) < 60 then
                        t.tournament ++ " · " ++ startsIn t model number

                    else
                        t.tournamentAt (hourOf t model number)
                   )
            )
        ]


{-| White text stays readable on both.
-}
gold : String
gold =
    "#a16207"


fire : String
fire =
    "#c2410c"



-- THE RESULT WINDOW


{-| What the game scored.
-}
resultPoints : UserConfig -> FrontendModel -> FrontendOnlineGame -> GameEnding -> Html FrontendMsg
resultPoints { t } model game ending =
    case game.tournament of
        Nothing ->
            text ""

        Just mark ->
            div [ style "margin" "0 0 16px", style "font-size" "0.8em", style "line-height" "1.6", Dom.idToAttribute (Dom.id "tournament-score") ]
                (case mark.score of
                    Just score ->
                        div []
                            [ text ("🏆 " ++ t.tournamentScored score.points)
                            , if score.doubled && score.points > 0 then
                                span [ style "margin-left" "8px" ] [ chip fire "x2" ]

                              else
                                text ""
                            ]
                            :: (case ( ending.result == Won, model.tournament.view |> Maybe.andThen .me ) of
                                    ( True, Just me ) ->
                                        if me.streak >= 2 then
                                            [ div [ style "font-size" "0.75em", style "margin-top" "6px" ] [ text t.tournamentOnFire ] ]

                                        else
                                            []

                                    _ ->
                                        []
                               )

                    Nothing ->
                        if ending.reason == ByAbort then
                            []

                        else
                            [ div [ style "font-size" "0.85em", style "opacity" "0.85" ] [ text t.tournamentTooLate ] ]
                )


{-| « Next game », which counts down by itself; nothing more in its last minutes.
-}
resultPrimary : UserConfig -> FrontendModel -> FrontendOnlineGame -> Html FrontendMsg
resultPrimary ({ t } as userConfig) model game =
    if goesOn model game then
        button
            (Button.primary userConfig ++ [ onClick (TournamentAsked TournamentPlay), Dom.idToAttribute (Dom.id "tournament-next") ])
            [ text
                (case model.tournament.nextAt of
                    Just at ->
                        t.tournamentNext ++ " · " ++ String.fromInt (max 0 (ceiling (toFloat (at - nowMs model) / 1000)))

                    Nothing ->
                        t.tournamentNext
                )
            ]

    else
        text ""


backButton : UserConfig -> Html FrontendMsg
backButton ({ t } as userConfig) =
    button (Button.secondary userConfig ++ [ style "line-height" "1.4", onClick NavigateToTournament, Dom.idToAttribute (Dom.id "tournament-see") ]) [ text t.tournamentSee ]


{-| After a ranked game, while a tournament runs or shortly before the next one.
-}
invitation : UserConfig -> FrontendModel -> FrontendOnlineGame -> Html FrontendMsg
invitation ({ t } as userConfig) model game =
    let
        now =
            serverNow model

        number =
            Rules.numberAt now

        offer label msg =
            button
                (Button.secondary userConfig ++ [ style "background-color" gold, style "line-height" "1.4", onClick msg, Dom.idToAttribute (Dom.id "tournament-offer") ])
                [ text ("🏆 " ++ label) ]
    in
    if not game.rated || game.tournament /= Nothing then
        text ""

    else if Rules.open number now then
        offer t.tournamentJoinNow (TournamentAsked TournamentPlay)

    else if now < Rules.startMs number && now >= Rules.startMs number - offeredBeforeMs then
        offer (t.tournament ++ " · " ++ startsIn t model number) NavigateToTournament

    else
        text ""



-- THE NOTICE


{-| At the bottom of whatever shows, for a few seconds. A tap opens the page, but never takes a player out of a game.
-}
notice : UserConfig -> FrontendModel -> Html FrontendMsg
notice { t } model =
    case model.tournament.notice of
        Nothing ->
            text ""

        Just { what } ->
            let
                playing =
                    case model.frontendGame of
                        Just (OnlineGame game) ->
                            game.ending == Nothing

                        Just (OfflineGame _) ->
                            True

                        Nothing ->
                            False
            in
            button
                [ onClick
                    (if playing then
                        DismissTournamentNotice

                     else
                        NavigateToTournament
                    )
                , Dom.idToAttribute (Dom.id "tournament-notice")
                , style "position" "fixed"
                , style "left" "50%"
                , style "transform" "translateX(-50%)"
                , style "bottom" "calc(env(safe-area-inset-bottom, 0px) + 14px)"
                , style "z-index" "1500"
                , style "width" "min(92vw, 420px)"
                , style "box-sizing" "border-box"
                , style "padding" "14px 16px"
                , style "border" "none"
                , style "border-radius" "12px"
                , style "background" gold
                , style "color" "white"
                , style "font-family" "inherit"
                , style "font-size" "0.7rem"
                , style "line-height" "1.6"
                , style "box-shadow" "0 6px 18px rgba(0, 0, 0, 0.35)"
                , style "cursor" "pointer"
                ]
                [ text
                    ("🏆 "
                        ++ (case what of
                                TournamentSoon ->
                                    t.tournamentSoon

                                TournamentOver number place players ->
                                    t.tournamentOver (hourOf t model number) place players
                           )
                    )
                ]



-- THE PAGE


page : UserConfig -> FrontendModel -> Html FrontendMsg
page ({ t, c } as userConfig) model =
    let
        now =
            serverNow model

        number =
            Rules.numberAt now

        isRunning =
            Rules.running number now

        -- The server's view may still be the one of the tournament that just ended
        current =
            model.tournament.view
                |> Maybe.andThen
                    (\view ->
                        if view.number == number then
                            Just view

                        else
                            Nothing
                    )

        players =
            current |> Maybe.map .players |> Maybe.withDefault 0

        small attrs content =
            div ([ style "font-size" "0.65em", style "line-height" "1.7", style "opacity" "0.85" ] ++ attrs) content

        rules =
            small [ Dom.idToAttribute (Dom.id "tournament-rules"), style "text-align" "left" ]
                [ div [] [ text t.tournamentRule ], div [ style "margin-top" "6px" ] [ text t.tournamentFireRule ], div [ style "margin-top" "6px" ] [ text t.tournamentRated ] ]
    in
    div
        (Container.card c
            ++ [ style "text-align" "center"
               , style "max-width" "460px"
               , style "width" "92%"
               , style "padding" "24px 16px"
               , style "color" c.text
               , style "max-height" "calc(100dvh - 90px)"
               , style "margin-top" "64px"
               , style "box-sizing" "border-box"
               , style "display" "flex"
               , style "flex-direction" "column"
               , style "gap" "12px"
               ]
        )
        [ div [ style "font-size" "clamp(0.8rem, 4.2vw, 1.05rem)", style "line-height" "1.4", Dom.idToAttribute (Dom.id "tournament-title") ]
            [ text ("🏆 " ++ t.tournamentOf (hourOf t model number)) ]
        , small [ style "letter-spacing" "0", Dom.idToAttribute (Dom.id "tournament-status") ]
            [ text
                (capital <|
                 if isRunning then
                    endsIn t model number ++ " · " ++ t.tournamentPlayers players

                 else
                    startsIn t model number ++ " · " ++ t.tournamentSigned players
                )
            ]
        , div [ style "display" "flex", style "justify-content" "center", style "gap" "5px", style "letter-spacing" "0", Dom.idToAttribute (Dom.id "tournament-hours") ]
            (Rules.dayFrom number |> List.map (viewHour userConfig model number))
        , div
            [ style "overflow-y" "auto"
            , style "min-height" "0"
            , style "flex" "1"
            , style "display" "flex"
            , style "flex-direction" "column"
            , style "gap" "10px"
            ]
            (case current of
                Nothing ->
                    [ T.text c "…" ]

                Just view ->
                    (if isRunning then
                        [ viewMe userConfig view
                        , div [ style "display" "flex", style "flex-direction" "column", style "gap" "6px", Dom.idToAttribute (Dom.id "standings") ]
                            (List.map (viewLine userConfig "standing")
                                (view.top
                                    ++ (case view.me of
                                            Just me ->
                                                if List.any .isMe view.top then
                                                    []

                                                else
                                                    [ me ]

                                            Nothing ->
                                                []
                                       )
                                )
                            )
                        , rules
                        ]

                     else
                        [ rules
                        , if List.isEmpty view.top then
                            text ""

                          else
                            div [ style "display" "flex", style "flex-wrap" "wrap", style "justify-content" "center", style "gap" "6px", Dom.idToAttribute (Dom.id "signed-up") ]
                                (List.map (viewSigned userConfig) view.top)
                        ]
                    )
                        ++ viewPrevious userConfig model view
                        ++ viewMedals userConfig view.medals
            )
        , viewActions userConfig model number (current |> Maybe.map (\view -> ( view.me /= Nothing, view.searching )))
        , button (Button.secondary userConfig ++ [ onClick ReturnToMenu, Dom.idToAttribute (Dom.id "tournament-back") ]) [ text t.backToMenu ]
        ]


viewHour : UserConfig -> FrontendModel -> Int -> Int -> Html FrontendMsg
viewHour { t, c } model current number =
    div
        ([ style "font-size" "0.6em"
         , style "padding" "6px 7px"
         , style "border-radius" "8px"
         , style "white-space" "nowrap"
         ]
            ++ (if number == current then
                    [ style "background" gold, style "color" "white", style "border" ("1px solid " ++ gold) ]

                else
                    [ style "border" ("1px solid " ++ c.border), style "opacity" "0.85" ]
               )
        )
        [ text (hourOf t model number) ]


viewActions : UserConfig -> FrontendModel -> Int -> Maybe ( Bool, Bool ) -> Html FrontendMsg
viewActions ({ t } as userConfig) model number state =
    let
        now =
            serverNow model

        note idName content =
            div [ style "font-size" "0.7em", style "line-height" "1.6", Dom.idToAttribute (Dom.id idName) ] [ text content ]

        column =
            div [ style "display" "flex", style "flex-direction" "column", style "gap" "10px" ]

        push =
            model.native |> Maybe.map .push
    in
    case state of
        Nothing ->
            text ""

        Just ( isIn, searching ) ->
            if Rules.open number now then
                if searching then
                    button
                        (Button.secondary userConfig ++ [ style "background-color" gold, style "line-height" "1.4", onClick (TournamentAsked TournamentStop), Dom.idToAttribute (Dom.id "tournament-stop") ])
                        [ text t.tournamentStop ]

                else
                    button
                        (Button.primary userConfig ++ [ onClick (TournamentAsked TournamentPlay), Dom.idToAttribute (Dom.id "tournament-play") ])
                        [ text t.tournamentPlay ]

            else if Rules.closing number now then
                note "tournament-closing" (t.tournamentClosing (hourOf t model (Rules.nextOf number)))

            else if isIn then
                column
                    [ note "tournament-in"
                        (if push == Just PushGranted then
                            t.tournamentInPush

                         else
                            t.tournamentIn (hourOf t model number)
                        )
                    , if push == Just PushPrompt then
                        button (Button.primary userConfig ++ [ onClick (PushPromptAnswered True), Dom.idToAttribute (Dom.id "tournament-remind") ]) [ text ("🔔 " ++ t.tournamentRemind) ]

                      else
                        text ""
                    ]

            else
                button
                    (Button.primary userConfig ++ [ onClick (TournamentAsked TournamentJoin), Dom.idToAttribute (Dom.id "tournament-join") ])
                    [ text t.tournamentJoin ]


viewMe : UserConfig -> TournamentView -> Html FrontendMsg
viewMe { t } view =
    case view.me of
        Nothing ->
            div [ style "font-size" "0.7em", style "line-height" "1.6", Dom.idToAttribute (Dom.id "tournament-not-in") ] [ text t.tournamentCall ]

        Just me ->
            div
                [ style "font-size" "0.7em", style "line-height" "1.7", Dom.idToAttribute (Dom.id "tournament-me") ]
                [ div [] [ text (t.tournamentPlace me.place view.players) ]
                , if me.streak >= 2 then
                    div [ Dom.idToAttribute (Dom.id "tournament-fire") ] [ text t.tournamentOnFire ]

                  else
                    text ""
                ]


viewSigned : UserConfig -> TournamentLine -> Html FrontendMsg
viewSigned { c } line =
    div
        [ style "font-size" "0.65rem"
        , style "padding" "8px 10px"
        , style "border-radius" "8px"
        , style "overflow-wrap" "anywhere"
        , style "border"
            (if line.isMe then
                "2px solid " ++ c.primary

             else
                "1px solid " ++ c.border
            )
        ]
        [ text line.name ]


{-| A row: the place, the name over its last games, the points. A tap opens the player's card.
-}
viewLine : UserConfig -> String -> TournamentLine -> Html FrontendMsg
viewLine { c } idName line =
    button
        [ onClick (OpenPlayerCard line.ref line.name line.rating)
        , Dom.idToAttribute (Dom.id (idName ++ "-" ++ String.fromInt line.place))
        , style "display" "flex"
        , style "align-items" "center"
        , style "gap" "8px"
        , style "width" "100%"
        , style "box-sizing" "border-box"
        , style "min-height" "44px"
        , style "padding" "6px 8px"
        , style "font-family" "inherit"
        , style "letter-spacing" "0"
        , style "color" "inherit"
        , style "background" "none"
        , style "text-align" "left"
        , style "cursor"
            (if line.isMe then
                "default"

             else
                "pointer"
            )
        , style "border-radius" "10px"
        , style "border"
            (if line.isMe then
                "2px solid " ++ c.primary

             else
                "1px solid " ++ c.border
            )
        ]
        [ span [ style "font-size" "0.7rem", style "min-width" "26px", style "text-align" "center", style "flex-shrink" "0" ] [ text (placeLabel line) ]
        , div [ style "flex" "1", style "min-width" "0", style "display" "flex", style "flex-direction" "column", style "gap" "5px" ]
            [ div [ style "font-size" "0.68rem", style "overflow" "hidden", style "text-overflow" "ellipsis", style "white-space" "nowrap" ]
                [ text line.name
                , span [ style "opacity" "0.6", style "font-size" "0.55rem", style "margin-left" "6px" ] [ text (Rating.label line.rating) ]
                ]
            , if String.isEmpty line.sheet then
                text ""

              else
                viewSheet line.sheet
            ]
        , if line.streak >= 2 then
            span [ style "font-size" "0.8rem", style "flex-shrink" "0" ] [ text "🔥" ]

          else
            text ""
        , span [ style "font-size" "0.85rem", style "flex-shrink" "0" ] [ text (String.fromInt line.points) ]
        ]


{-| A medal for the first three with points.
-}
placeLabel : TournamentLine -> String
placeLabel line =
    case ( line.points > 0, line.place ) of
        ( True, 1 ) ->
            "🥇"

        ( True, 2 ) ->
            "🥈"

        ( True, 3 ) ->
            "🥉"

        _ ->
            String.fromInt line.place


{-| The last games, a digit each, the doubled ones in orange, as on Lichess.
-}
viewSheet : String -> Html msg
viewSheet sheet =
    div [ style "display" "flex", style "align-items" "center", style "gap" "4px", style "font-size" "0.55rem", style "overflow" "hidden", style "height" "14px" ]
        (Rules.sheetMarks (String.right 12 sheet)
            |> List.map
                (\mark ->
                    if mark.doubled then
                        chip fire (String.fromInt mark.points)

                    else
                        span [ style "opacity" "0.8" ] [ text (String.fromInt mark.points) ]
                )
        )


chip : String -> String -> Html msg
chip color label =
    span [ style "background" color, style "color" "white", style "border-radius" "4px", style "padding" "2px 3px", style "line-height" "1" ] [ text label ]


viewPrevious : UserConfig -> FrontendModel -> TournamentView -> List (Html FrontendMsg)
viewPrevious ({ t } as userConfig) model view =
    case view.previous of
        Nothing ->
            []

        Just previous ->
            [ div [ style "font-size" "0.65em", style "opacity" "0.75", style "text-align" "left", style "margin-top" "6px" ]
                [ text (t.tournamentPrevious (hourOf t model previous.number)) ]
            , div [ style "display" "flex", style "flex-direction" "column", style "gap" "6px", Dom.idToAttribute (Dom.id "last-podium") ]
                (List.map (viewLine userConfig "podium") previous.podium)
            , case previous.me of
                Just me ->
                    div [ style "font-size" "0.65em", style "line-height" "1.6" ] [ text (t.tournamentPlace me.place previous.players) ]

                Nothing ->
                    text ""
            ]


viewMedals : UserConfig -> Medals -> List (Html FrontendMsg)
viewMedals { t } medals =
    if medals.gold + medals.silver + medals.bronze == 0 then
        []

    else
        [ div [ style "font-size" "0.7em", style "line-height" "1.7", Dom.idToAttribute (Dom.id "medals") ]
            [ text
                (t.tournamentMedals
                    ++ " "
                    ++ String.join "  "
                        (List.filterMap
                            (\( emoji, count ) ->
                                if count > 0 then
                                    Just (emoji ++ " " ++ String.fromInt count)

                                else
                                    Nothing
                            )
                            [ ( "🥇", medals.gold ), ( "🥈", medals.silver ), ( "🥉", medals.bronze ) ]
                        )
                )
            ]
        ]
