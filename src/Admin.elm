module Admin exposing (view)

{-| The admin page (/admin), for the admins only (Admins: Charles's account).
The server sends it to an admin's session and to nobody else (Feedback.adminView):

  - what players said by shaking their phone (or "Report a problem"), with the
    picture of their screen on demand;
  - the trusted players: their feedback wakes the developer's Claude session
    at once (scripts/retours.py); add one by pseudo, remove one with ✕.

-}

import Effect.Browser.Dom as Dom
import Effect.Time
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (onClick, onInput, onSubmit)
import SeqDict
import Time
import Types exposing (..)


view : UserConfig -> FrontendModel -> Html FrontendMsg
view { c } model =
    let
        box =
            [ style "background-color" c.secondaryBackground
            , style "color" c.text
            , style "border-radius" "15px"
            , style "padding" "20px"
            , style "max-width" "900px"
            , style "width" "95%"
            , style "box-sizing" "border-box"
            , style "font-size" "14px"
            , style "max-height" "85vh"
            , style "overflow" "auto"
            , style "text-align" "left"
            , Dom.idToAttribute (Dom.id "admin")
            ]
    in
    case model.admin of
        Just admin ->
            div box
                [ h2 [] [ text "Admin" ]
                , p []
                    [ text
                        (String.fromInt admin.accounts
                            ++ " comptes, "
                            ++ String.fromInt admin.guests
                            ++ " invités, "
                            ++ String.fromInt admin.connected
                            ++ " connectés, "
                            ++ String.fromInt admin.liveGames
                            ++ " parties en cours"
                        )
                    , text " "
                    , button [ onClick AdminRefresh ] [ text "↻" ]
                    ]
                , h3 [] [ text "Personnes de confiance" ]
                , p [ style "opacity" "0.7" ] [ text "Leurs retours réveillent la session Claude tout de suite ; ceux des autres arrivent seulement sur le Telegram de Charles." ]
                , div [] (List.map viewTrusted admin.trusted)
                , Html.form [ onSubmit (AdminTrust model.adminTrustInput True), style "margin" "10px 0" ]
                    [ input
                        [ value model.adminTrustInput
                        , onInput UpdateAdminTrustInput
                        , placeholder "pseudo d'un compte"
                        , Dom.idToAttribute (Dom.id "admin-trust-input")
                        , style "padding" "6px"
                        , style "font-size" "16px"
                        ]
                        []
                    , button [ type_ "submit", Dom.idToAttribute (Dom.id "admin-trust-add"), style "margin-left" "6px" ] [ text "Ajouter" ]
                    , span [ style "margin-left" "10px" ] [ text admin.notice ]
                    ]
                , h3 [] [ text ("Retours (" ++ String.fromInt (List.length admin.feedbacks) ++ ")") ]
                , div [] (List.map (viewFeedback model) admin.feedbacks)
                ]

        Nothing ->
            div box
                [ text
                    (case model.me of
                        Just me ->
                            if me.admin then
                                "…"

                            else
                                "Admin : réservé aux admins (connecte-toi avec ton compte dans Mon profil)."

                        Nothing ->
                            "…"
                    )
                ]


viewTrusted : TrustedPlayer -> Html FrontendMsg
viewTrusted player =
    span
        [ style "display" "inline-block"
        , style "margin" "3px 6px 3px 0"
        , style "padding" "4px 10px"
        , style "border-radius" "12px"
        , style "background-color" "rgba(127,127,127,0.25)"
        ]
        [ text player.name
        , button
            [ onClick (AdminTrust player.id False)
            , style "margin-left" "6px"
            , style "background" "none"
            , style "border" "none"
            , style "color" "inherit"
            , style "cursor" "pointer"
            ]
            [ text "✕" ]
        ]


viewFeedback : FrontendModel -> FeedbackRow -> Html FrontendMsg
viewFeedback model f =
    div
        [ style "border-top" "1px solid rgba(127,127,127,0.35)"
        , style "padding" "10px 0"
        ]
        [ div [ style "opacity" "0.75", style "font-size" "12px" ]
            [ text
                ("#"
                    ++ String.fromInt f.id
                    ++ " · "
                    ++ f.name
                    ++ (if f.signedIn then
                            ""

                        else
                            " (invité)"
                       )
                    ++ (if f.trusted then
                            " · confiance"

                        else
                            ""
                       )
                    ++ " · "
                    ++ dateLabel f.at
                )
            ]
        , div [ style "white-space" "pre-wrap", style "margin" "4px 0" ]
            [ text
                (if f.text == "" then
                    "(seulement la capture)"

                 else
                    f.text
                )
            ]
        , details [ style "font-size" "12px", style "opacity" "0.75" ]
            [ summary [] [ text "contexte" ]
            , div [ style "white-space" "pre-wrap" ] [ text f.context ]
            ]
        , if f.hasShot then
            case SeqDict.get f.id model.adminShots of
                Just "" ->
                    div [ style "font-size" "12px" ] [ text "capture introuvable" ]

                Just picture ->
                    img [ src picture, style "max-width" "260px", style "border-radius" "8px", style "margin-top" "6px" ] []

                Nothing ->
                    button [ onClick (AdminShowShot f.id), style "margin-top" "4px" ] [ text "Voir la capture" ]

          else
            text ""
        ]


{-| "15/12 14:25" in UTC+7 (Bangkok, where Charles reads it). -}
dateLabel : Effect.Time.Posix -> String
dateLabel time =
    let
        local =
            Time.millisToPosix (Effect.Time.posixToMillis time + 7 * 3600000)

        two n =
            String.padLeft 2 '0' (String.fromInt n)
    in
    two (Time.toDay Time.utc local)
        ++ "/"
        ++ two (monthNumber (Time.toMonth Time.utc local))
        ++ " "
        ++ two (Time.toHour Time.utc local)
        ++ ":"
        ++ two (Time.toMinute Time.utc local)


monthNumber : Time.Month -> Int
monthNumber month =
    case month of
        Time.Jan ->
            1

        Time.Feb ->
            2

        Time.Mar ->
            3

        Time.Apr ->
            4

        Time.May ->
            5

        Time.Jun ->
            6

        Time.Jul ->
            7

        Time.Aug ->
            8

        Time.Sep ->
            9

        Time.Oct ->
            10

        Time.Nov ->
            11

        Time.Dec ->
            12
