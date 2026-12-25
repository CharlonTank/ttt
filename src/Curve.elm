module Curve exposing (add, thin, view)

{-| A player's rating over time, as in Tamalou (its owner, 13/12/2026: « une courbe ... comme lichess »): one point after
each rated game, newest first, kept in the profile.

  - The first rated game brings two points: the rating before it, when it started, then the one after.
  - The newest 60 points stay as they are; beyond, one a day, the day's last; 240 in all.

The drawing is one line on one scale: the lowest and the highest rating are written on their grid lines, the last point
is ringed, and under it how long ago the first and the last points were.

-}

import Html exposing (Html)
import List.Extra
import Svg
import Svg.Attributes as SA
import Theme exposing (Theme)
import Types exposing (CurvePoint)


newestKept : Int
newestKept =
    60


totalKept : Int
totalKept =
    240


{-| `startedAt` and `endedAt`: the game's, in milliseconds.
-}
add : { startedAt : Int, endedAt : Int, before : Float, after : Float } -> List CurvePoint -> List CurvePoint
add game curve =
    let
        point at rating =
            { at = at // 1000, rating = round rating }
    in
    (point game.endedAt game.after
        :: (if List.isEmpty curve then
                [ point game.startedAt game.before ]

            else
                curve
           )
    )
        |> thin


thin : List CurvePoint -> List CurvePoint
thin curve =
    List.take newestKept curve
        ++ (List.drop newestKept curve |> List.Extra.uniqueBy (\point -> point.at // (24 * 3600)))
        |> List.take totalKept



-- THE DRAWING


width : Float
width =
    300


height : Float
height =
    96


{-| `ago`: how long ago a point was, in the player's language. Nothing to draw before two points: `empty` says so.
-}
view : Theme -> { ago : Int -> String, label : String, empty : String } -> List CurvePoint -> Html msg
view c texts curve =
    case ( curve, List.reverse curve ) of
        ( last :: _ :: _, first :: _ ) ->
            draw c texts (List.reverse curve) first last

        _ ->
            Html.div [ SA.style "font-size:0.65rem;opacity:0.7;line-height:1.5;padding:12px 0" ] [ Html.text texts.empty ]


draw : Theme -> { a | ago : Int -> String, label : String } -> List CurvePoint -> CurvePoint -> CurvePoint -> Html msg
draw c texts points first last =
    let
        ratings =
            List.map .rating points

        low =
            List.minimum ratings |> Maybe.withDefault last.rating

        high =
            List.maximum ratings |> Maybe.withDefault last.rating

        -- A few points up or down must not look like a cliff
        room =
            toFloat (max 0 (40 - (high - low))) / 2

        ( left, right ) =
            -- Room for four digits of the pixel font
            ( 50, width - 8 )

        ( top, bottom ) =
            ( 10, height - 22 )

        xOf at =
            if last.at == first.at then
                right

            else
                left + (right - left) * toFloat (at - first.at) / toFloat (last.at - first.at)

        yOf rating =
            bottom - (bottom - top) * (toFloat rating - (toFloat low - room)) / (toFloat (high - low) + 2 * room)

        coordinates point =
            String.fromFloat (xOf point.at) ++ "," ++ String.fromFloat (yOf point.rating)

        line =
            "M" ++ String.join " L" (List.map coordinates points)

        -- Labels closer than their height would touch: the lowest alone then
        levels =
            if yOf low - yOf high < 11 then
                [ low ]

            else
                [ high, low ]

        gridLine rating =
            Svg.g []
                [ Svg.line
                    [ SA.x1 (String.fromFloat left)
                    , SA.x2 (String.fromFloat right)
                    , SA.y1 (String.fromFloat (yOf rating))
                    , SA.y2 (String.fromFloat (yOf rating))
                    , SA.stroke c.text
                    , SA.strokeOpacity "0.18"
                    , SA.strokeWidth "1"
                    ]
                    []
                , ink [ SA.x (String.fromFloat (left - 6)), SA.y (String.fromFloat (yOf rating + 3)), SA.textAnchor "end" ] (String.fromInt rating)
                ]

        ink attributes content =
            Svg.text_ ([ SA.fill c.text, SA.fillOpacity "0.75", SA.fontSize "9" ] ++ attributes) [ Svg.text content ]

        -- Wider than the point, for a mouse: its rating and its day
        target point =
            Svg.circle [ SA.cx (String.fromFloat (xOf point.at)), SA.cy (String.fromFloat (yOf point.rating)), SA.r "8", SA.fill "transparent" ]
                [ Svg.title [] [ Svg.text (String.fromInt point.rating ++ " · " ++ texts.ago point.at) ] ]
    in
    Svg.svg
        [ SA.viewBox ("0 0 " ++ String.fromFloat width ++ " " ++ String.fromFloat height)
        , SA.width "100%"
        , SA.class "rating-curve"
        , SA.style "display:block"
        ]
        ([ Svg.title [] [ Svg.text (texts.label ++ " : " ++ String.fromInt first.rating ++ " → " ++ String.fromInt last.rating) ] ]
            ++ List.map gridLine levels
            ++ [ Svg.path
                    [ SA.d (line ++ " L" ++ String.fromFloat right ++ "," ++ String.fromFloat bottom ++ " L" ++ String.fromFloat (xOf first.at) ++ "," ++ String.fromFloat bottom ++ " Z")
                    , SA.fill c.primary
                    , SA.fillOpacity "0.12"
                    ]
                    []
               , Svg.path [ SA.d line, SA.fill "none", SA.stroke c.primary, SA.strokeWidth "2", SA.strokeLinejoin "round", SA.strokeLinecap "round" ] []
               , Svg.circle
                    [ SA.cx (String.fromFloat (xOf last.at)), SA.cy (String.fromFloat (yOf last.rating)), SA.r "4.5", SA.fill c.primary, SA.stroke c.background, SA.strokeWidth "2" ]
                    []
               , ink [ SA.x (String.fromFloat left), SA.y (String.fromFloat (height - 6)) ]
                    (if texts.ago first.at == texts.ago last.at then
                        ""

                     else
                        texts.ago first.at
                    )
               , ink [ SA.x (String.fromFloat right), SA.y (String.fromFloat (height - 6)), SA.textAnchor "end" ] (texts.ago last.at)
               ]
            ++ List.map target points
        )
