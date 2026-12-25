module Friends.View exposing (dot, friends, onlineCount, presenceOf, stillMatching)

{-| The friends page: a search, the players I follow, those who follow me. The rules are in Friends.
-}

import Effect.Browser.Dom as Dom
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (onClick, onInput)
import I18n exposing (Translation)
import List.Extra
import Palette.Button as Button
import Palette.Container as Container
import Palette.Typography as T
import Rating
import Types exposing (..)


{-| How many of the players I follow are there, for the home screen's button.
-}
onlineCount : FrontendModel -> Int
onlineCount model =
    model.friends
        |> Maybe.map (.following >> List.filter (\row -> row.presence /= PresenceAway) >> List.length)
        |> Maybe.withDefault 0


{-| The rows found so far that fit the new text; none left: wait for the server rather than say there is nobody.
-}
stillMatching : String -> List FriendRow -> Maybe (List FriendRow)
stillMatching search rows =
    case List.filter (\row -> String.contains (String.toLower (String.trim search)) (String.toLower row.name)) rows of
        [] ->
            Nothing

        some ->
            Just some


{-| What I know of a player: from my lists or the last search.
-}
presenceOf : String -> FrontendModel -> Maybe FriendRow
presenceOf ref model =
    (Maybe.map (\list -> list.following ++ list.followers) model.friends |> Maybe.withDefault [])
        ++ Maybe.withDefault [] model.playersFound
        |> List.Extra.find (\row -> row.ref == ref)


presenceText : Translation -> Presence -> String
presenceText t presence =
    case presence of
        PresenceOnline ->
            t.presenceOnline

        PresencePlaying ->
            t.presencePlaying

        PresenceAway ->
            t.presenceAway


dot : Presence -> Html msg
dot presence =
    span
        [ style "display" "inline-block"
        , style "width" "10px"
        , style "height" "10px"
        , style "border-radius" "50%"
        , style "flex-shrink" "0"
        , style "background"
            (case presence of
                PresenceOnline ->
                    "#4CAF50"

                PresencePlaying ->
                    "#f5a623"

                PresenceAway ->
                    "rgba(128, 128, 128, 0.5)"
            )
        ]
        []


friends : UserConfig -> FrontendModel -> Html FrontendMsg
friends ({ t, c } as userConfig) model =
    let
        section title idName rows =
            if List.isEmpty rows then
                []

            else
                [ div [ style "font-size" "0.65em", style "opacity" "0.75", style "text-align" "left", style "margin-top" "6px" ] [ text title ]
                , div [ style "display" "flex", style "flex-direction" "column", style "gap" "8px", Dom.idToAttribute (Dom.id idName) ]
                    (List.indexedMap (viewRow userConfig idName) rows)
                ]

        searching =
            String.length (String.trim model.friendSearch) >= 2
    in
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
        [ T.h2 c t.friends
        , input
            [ value model.friendSearch
            , onInput UpdateFriendSearch
            , placeholder t.searchPlayer
            , maxlength 24
            , attribute "autocapitalize" "none"
            , attribute "autocomplete" "off"
            , attribute "aria-label" t.searchPlayer
            , Dom.idToAttribute (Dom.id "friend-search")
            , style "padding" "12px"
            , style "font-family" "inherit"

            -- 16px: below it, iOS zooms the page on a tap
            , style "font-size" "16px"
            , style "border" ("1px solid " ++ c.border)
            , style "border-radius" "8px"
            , style "background" "transparent"
            , style "color" c.text
            , style "width" "100%"
            , style "box-sizing" "border-box"
            ]
            []
        , div [ style "overflow-y" "auto", style "min-height" "0", style "flex" "1", style "display" "flex", style "flex-direction" "column", style "gap" "8px" ]
            (if searching then
                case model.playersFound of
                    Nothing ->
                        [ T.text c "…" ]

                    Just [] ->
                        [ div [ style "font-size" "0.7em", style "opacity" "0.8", style "padding" "10px", Dom.idToAttribute (Dom.id "nobody-found") ] [ text t.nobodyFound ] ]

                    Just rows ->
                        section t.playersFound "players-found" rows

             else
                case model.friends of
                    Nothing ->
                        [ T.text c "…" ]

                    Just list ->
                        if List.isEmpty list.following && List.isEmpty list.followers then
                            [ div [ style "font-size" "0.7em", style "line-height" "1.6", style "opacity" "0.85", style "padding" "10px", Dom.idToAttribute (Dom.id "no-friends") ] [ text t.noFriendsYet ] ]

                        else
                            section t.youFollow "following" list.following
                                ++ section t.followYou "followers" list.followers
            )
        , button (Button.secondary userConfig ++ [ onClick ReturnToMenu, Dom.idToAttribute (Dom.id "friends-back") ]) [ text t.backToMenu ]
        ]


viewRow : UserConfig -> String -> Int -> FriendRow -> Html FrontendMsg
viewRow { t, c } list index row =
    let
        action idName label color msg =
            button
                [ onClick msg
                , Dom.idToAttribute (Dom.id (idName ++ "-" ++ list ++ "-" ++ String.fromInt index))
                , style "font-family" "inherit"
                , style "font-size" "0.62rem"
                , style "color" "white"
                , style "background" color
                , style "border" "none"
                , style "border-radius" "8px"
                , style "padding" "0 12px"
                , style "min-height" "44px"
                , style "cursor" "pointer"
                , style "flex-shrink" "0"
                ]
                [ text label ]
    in
    div
        [ style "display" "flex"
        , style "align-items" "center"
        , style "gap" "8px"
        , style "border" ("1px solid " ++ c.border)
        , style "border-radius" "10px"
        , style "padding" "6px 8px"
        ]
        [ button
            [ onClick (OpenPlayerCard row.ref row.name row.rating)
            , Dom.idToAttribute (Dom.id ("friend-" ++ list ++ "-" ++ String.fromInt index))
            , style "display" "flex"
            , style "align-items" "center"
            , style "gap" "10px"
            , style "flex" "1"
            , style "min-width" "0"
            , style "min-height" "44px"
            , style "font-family" "inherit"
            , style "color" "inherit"
            , style "background" "none"
            , style "border" "none"
            , style "padding" "0"
            , style "text-align" "left"
            , style "cursor" "pointer"
            ]
            [ dot row.presence
            , div [ style "min-width" "0", style "display" "flex", style "flex-direction" "column", style "gap" "6px" ]
                [ div [ style "font-size" "0.7rem", style "overflow" "hidden", style "text-overflow" "ellipsis", style "white-space" "nowrap" ] [ text row.name ]
                , div [ style "font-size" "0.55rem", style "opacity" "0.75", style "white-space" "nowrap" ]
                    [ text (Rating.label row.rating ++ " · " ++ presenceText t row.presence) ]
                ]
            ]
        , if row.presence == PresenceOnline then
            action "invite" t.invite c.success (InvitePlayer row.ref)

          else if not row.followed then
            action "follow" t.follow c.primary (FollowPlayer row.ref True)

          else
            text ""
        ]
