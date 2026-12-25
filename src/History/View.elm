module History.View exposing (ago, myGames, replay)

{-| "My games" (opened from My profile) and the replay of one of them. The
board itself comes from Frontend (viewBigBoard), the same as in a game.
-}

import Color
import Effect.Browser.Dom as Dom
import Effect.Time
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (onClick)
import I18n exposing (Translation)
import Palette.Button as Button
import Palette.Container as Container
import Palette.Typography as T
import Rating
import SvgIcons
import Theme exposing (Theme)
import Types exposing (..)


{-| How long ago, by this device's clock.
-}
ago : Translation -> Effect.Time.Posix -> Effect.Time.Posix -> String
ago t now then_ =
    let
        minutes =
            (Effect.Time.posixToMillis now - Effect.Time.posixToMillis then_) // 60000
    in
    if minutes < 1 then
        t.justNow

    else if minutes < 60 then
        t.minutesAgo minutes

    else if minutes < 24 * 60 then
        t.hoursAgo (minutes // 60)

    else if minutes < 30 * 24 * 60 then
        t.daysAgo (minutes // (24 * 60))

    else
        t.monthsAgo (minutes // (30 * 24 * 60))


opponentName : Translation -> String -> String
opponentName t name =
    if String.isEmpty name then
        t.deletedPlayer

    else
        name


signed : Int -> String
signed change =
    if change > 0 then
        "+" ++ String.fromInt change

    else
        String.fromInt change


changeColor : Theme -> Int -> String
changeColor c change =
    if change > 0 then
        c.success

    else if change < 0 then
        c.danger

    else
        c.text


myGames : UserConfig -> FrontendModel -> Html FrontendMsg
myGames ({ t, c } as userConfig) model =
    div
        (Container.card c
            ++ [ style "text-align" "center"
               , style "max-width" "460px"
               , style "width" "92%"
               , style "padding" "30px 20px"
               , style "color" c.text
               , style "max-height" "calc(100dvh - 90px)"
               , style "margin-top" "64px"
               , style "box-sizing" "border-box"
               , style "display" "flex"
               , style "flex-direction" "column"
               , style "gap" "12px"
               ]
        )
        [ T.h2 c t.myGames
        , case model.myGames of
            Nothing ->
                T.text c "…"

            Just [] ->
                div [ Dom.idToAttribute (Dom.id "no-games") ] [ T.text c t.noGamesYet ]

            Just games ->
                div [ style "overflow-y" "auto", style "min-height" "0", style "flex" "1" ]
                    [ div
                        [ style "display" "flex"
                        , style "flex-direction" "column"
                        , style "gap" "8px"
                        , Dom.idToAttribute (Dom.id "my-games-list")
                        ]
                        (List.indexedMap (gameRow userConfig model.now) games)
                    ]
        , button (Button.secondary userConfig ++ [ onClick NavigateToAccount, Dom.idToAttribute (Dom.id "my-games-back") ]) [ text t.back ]
        ]


gameRow : UserConfig -> Effect.Time.Posix -> Int -> GameSummary -> Html FrontendMsg
gameRow { t, c } now index game =
    let
        ( resultText, resultColor ) =
            case game.result of
                Won ->
                    ( t.gameWon, c.success )

                Lost ->
                    ( t.gameLost, c.danger )

                Draw ->
                    ( t.gameDrawn, c.text )

        small attributes content =
            div ([ style "font-size" "0.8em", style "opacity" "0.75", style "white-space" "nowrap" ] ++ attributes) [ text content ]

        column align =
            div
                [ style "display" "flex"
                , style "flex-direction" "column"
                , style "gap" "6px"
                , style "text-align" align
                , style "min-width" "0"
                ]
    in
    button
        [ onClick (OpenReplay game.id)
        , Dom.idToAttribute (Dom.id ("my-game-" ++ String.fromInt index))
        , style "display" "flex"
        , style "justify-content" "space-between"
        , style "align-items" "center"
        , style "gap" "10px"
        , style "width" "100%"
        , style "box-sizing" "border-box"
        , style "padding" "10px 12px"
        , style "border" ("1px solid " ++ c.border)
        , style "border-radius" "10px"
        , style "background" "none"
        , style "color" c.text
        , style "font-family" "inherit"
        , style "font-size" "0.65em"
        , style "letter-spacing" "inherit"
        , style "line-height" "inherit"
        , style "cursor" "pointer"
        ]
        [ column "left"
            [ div [ style "overflow" "hidden", style "text-overflow" "ellipsis", style "white-space" "nowrap" ]
                [ text (opponentName t game.opponent) ]
            , small [] (ago t now game.endedAt)
            ]
        , column "right"
            [ div [ style "color" resultColor, style "white-space" "nowrap" ] [ text resultText ]
            , case game.change of
                Just change ->
                    small [ style "color" (changeColor c change), style "opacity" "1" ] (signed change)

                Nothing ->
                    small [] t.friendlyShort
            ]
        ]


replay : UserConfig -> (Replay -> Html FrontendMsg) -> ReplayPage -> Html FrontendMsg
replay ({ t, c } as userConfig) viewBoard page =
    let
        backButton =
            button
                (Button.secondary userConfig ++ [ onClick LeaveReplay, style "width" "100%", Dom.idToAttribute (Dom.id "replay-back") ])
                [ text t.back ]
    in
    case page of
        ReplayOpen shown ->
            -- Laid out as a game (Frontend.viewGame)
            div
                [ style "display" "flex"
                , style "flex-direction" "column"
                , style "padding-top" "56px"
                , style "padding-bottom" "10px"
                , style "border-radius" "20px"
                , style "box-shadow" "0 10px 30px rgba(0, 0, 0, 0.1)"
                , style "width" "100%"
                , style "max-width" "100vh"
                , style "margin" "auto"
                , style "box-sizing" "border-box"
                , style "position" "relative"
                , style "height" "100%"
                , style "background-color" c.background
                , style "color" c.text
                , Dom.idToAttribute (Dom.id "replay")
                ]
                [ div [ style "padding" "10px", style "flex-shrink" "0" ] [ viewSeats userConfig shown.game ]
                , div
                    [ style "flex" "1"
                    , style "display" "flex"
                    , style "align-items" "center"
                    , style "justify-content" "center"
                    , style "min-height" "0"
                    , style "padding" "10px"
                    ]
                    [ div [ style "width" "min(100%, calc(100vh - 360px))", style "aspect-ratio" "1/1" ] [ viewBoard shown ] ]
                , div
                    [ style "padding" "10px"
                    , style "flex-shrink" "0"
                    , style "display" "flex"
                    , style "flex-direction" "column"
                    , style "gap" "10px"
                    ]
                    [ viewControls userConfig shown, backButton ]
                ]

        ReplayLoading ->
            viewNote userConfig "…" backButton

        ReplayMissing ->
            viewNote userConfig t.replayMissing backButton


viewNote : UserConfig -> String -> Html FrontendMsg -> Html FrontendMsg
viewNote { c } note backButton =
    div (Container.card c ++ [ style "text-align" "center", style "max-width" "400px", style "width" "90%", style "box-sizing" "border-box" ])
        [ div [ style "margin-bottom" "20px", Dom.idToAttribute (Dom.id "replay-note") ] [ T.text c note ]
        , backButton
        ]


{-| The opponent above, the player below, and how it ended in between.
-}
viewSeats : UserConfig -> ReplayGame -> Html FrontendMsg
viewSeats { t, c } game =
    let
        ( opponentSymbol, opponentColor ) =
            symbolOf
                (case game.selfSide of
                    X ->
                        O

                    O ->
                        X
                )

        ( mySymbol, myColor ) =
            symbolOf game.selfSide

        seatLine symbol color name tag rating =
            div
                [ style "display" "flex"
                , style "align-items" "center"
                , style "justify-content" "space-between"
                , style "gap" "8px"
                , style "padding" "4px 10px"
                ]
                [ div [ style "display" "flex", style "align-items" "center", style "gap" "8px", style "min-width" "0" ]
                    [ span [ class "game-symbol", style "font-size" "1.6em", style "font-weight" "bold", style "color" color ] [ text symbol ]
                    , span [ style "overflow" "hidden", style "text-overflow" "ellipsis", style "white-space" "nowrap" ] [ text name ]
                    , span [ style "opacity" "0.6" ] [ text tag ]
                    ]
                , span [ style "opacity" "0.8", style "white-space" "nowrap" ] [ text (Rating.label rating) ]
                ]
    in
    div [ style "font-size" "0.7em", style "display" "flex", style "flex-direction" "column", style "gap" "2px", style "text-align" "center" ]
        [ seatLine opponentSymbol opponentColor (opponentName t game.opponent.name) "" game.opponent.rating
        , div [ style "display" "flex", style "justify-content" "center", style "gap" "10px", Dom.idToAttribute (Dom.id "replay-result") ]
            [ text
                (case game.result of
                    Won ->
                        t.youWon

                    Lost ->
                        t.youLost

                    Draw ->
                        t.draw
                )
            , case game.change of
                Just change ->
                    span [ style "color" (changeColor c change) ] [ text (signed change) ]

                Nothing ->
                    text ""
            ]
        , case ( game.reason, game.result ) of
            ( ByForfeit, Won ) ->
                reasonLine t.opponentResigned

            ( ByForfeit, Lost ) ->
                reasonLine t.youResigned

            ( ByTimeout, Won ) ->
                reasonLine t.opponentTimedOut

            ( ByTimeout, Lost ) ->
                reasonLine t.youTimedOut

            _ ->
                text ""
        , seatLine mySymbol myColor game.me.name t.youTag game.me.rating
        ]


reasonLine : String -> Html msg
reasonLine reason =
    div [ style "font-size" "0.85em", style "opacity" "0.75" ] [ text reason ]


symbolOf : PlayerSide -> ( String, String )
symbolOf side =
    -- Same colours as the marks on the board
    case side of
        X ->
            ( "X", Color.danger )

        O ->
            ( "O", Color.primary )


viewControls : UserConfig -> Replay -> Html FrontendMsg
viewControls { t, c } shown =
    let
        moves =
            List.length shown.moveHistory

        position =
            shown.currentMoveIndex + 1

        control htmlId label enabled msg icon =
            button
                [ onClick msg
                , Dom.idToAttribute (Dom.id htmlId)
                , attribute "aria-label" label
                , style "flex" "1"
                , style "min-height" "44px"
                , style "padding" "8px"
                , style "display" "flex"
                , style "align-items" "center"
                , style "justify-content" "center"
                , style "background-color"
                    (if enabled then
                        Color.primary

                     else
                        Color.disabled
                    )
                , style "border" "none"
                , style "border-radius" "6px"
                , style "cursor"
                    (if enabled then
                        "pointer"

                     else
                        "not-allowed"
                    )
                ]
                [ icon ]
    in
    div [ style "display" "flex", style "flex-direction" "column", style "gap" "10px" ]
        [ div [ style "font-size" "0.7em", style "text-align" "center", style "color" c.text, Dom.idToAttribute (Dom.id "replay-position") ]
            [ text (t.moveCount position moves) ]
        , div [ style "display" "flex", style "gap" "8px" ]
            [ control "replay-first" t.replayFirst (position > 0) (ReplayGoTo FirstPosition) SvgIcons.replayFirst
            , control "replay-previous" t.replayPrevious (position > 0) (ReplayGoTo PreviousMove) SvgIcons.replayPrevious
            , if shown.playing then
                control "replay-play" t.replayPause True ReplayPlayPause SvgIcons.replayPause

              else
                control "replay-play" t.replayPlay (moves > 0) ReplayPlayPause SvgIcons.replayPlay
            , control "replay-next" t.replayNext (position < moves) (ReplayGoTo NextMove) SvgIcons.replayNext
            , control "replay-last" t.replayLast (position < moves) (ReplayGoTo LastPosition) SvgIcons.replayLast
            ]
        ]
