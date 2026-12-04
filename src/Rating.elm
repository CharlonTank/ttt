module Rating exposing
    ( Rating
    , Tier(..)
    , expected
    , initial
    , isLeaderboardEligible
    , isProvisional
    , label
    , nextTierAt
    , tierFor
    , tierLabel
    , updatePair
    , updateSingle
    )

{-| Glicko-2 ratings, like Lichess, Tamalou and Makhos: a value, a deviation
(how unsure the value is) and a volatility. A newcomer is 1500 with a deviation
of 350 and shows as "1500?"; the "?" stays while the deviation is at least 110,
about ten games. The first games move a rating by a hundred points or more,
later ones by ten or so.

The maths is Glickman's algorithm for one rating period, one game at a time
(copied from Makhos's Rating.elm).

-}


type alias Rating =
    { value : Float
    , deviation : Float
    , volatility : Float
    }


type Tier
    = Unranked
    | Bronze
    | Silver
    | Gold
    | Platinum
    | Diamond
    | Master


initial : Rating
initial =
    { value = 1500
    , deviation = 350
    , volatility = 0.06
    }


isProvisional : Rating -> Bool
isProvisional rating =
    rating.deviation >= 110


{-| Established ratings always appear; provisional ones after five rated games,
so a young ladder still fills up.
-}
isLeaderboardEligible : Int -> Rating -> Bool
isLeaderboardEligible games rating =
    not (isProvisional rating) || games >= 5


{-| "1500?" while provisional, "1500" once settled.
-}
label : Rating -> String
label rating =
    String.fromInt (round rating.value)
        ++ (if isProvisional rating then
                "?"

            else
                ""
           )


{-| No tier until the rating has settled, so nobody gets Platinum from one
lucky first game. The bots span 900 to 2100 (see Bots): a beginner settles in
Bronze or Silver, someone who reads where they send the opponent in Gold or
Platinum, the best bots and players in Diamond and Master.
-}
tierFor : Rating -> Tier
tierFor rating =
    if isProvisional rating then
        Unranked

    else if rating.value >= 2050 then
        Master

    else if rating.value >= 1850 then
        Diamond

    else if rating.value >= 1700 then
        Platinum

    else if rating.value >= 1550 then
        Gold

    else if rating.value >= 1350 then
        Silver

    else
        Bronze


{-| The rating where the next tier starts, for "Gold at 1550" on the home screen.
-}
nextTierAt : Rating -> Maybe ( Tier, Int )
nextTierAt rating =
    case tierFor rating of
        Unranked ->
            Nothing

        Bronze ->
            Just ( Silver, 1350 )

        Silver ->
            Just ( Gold, 1550 )

        Gold ->
            Just ( Platinum, 1700 )

        Platinum ->
            Just ( Diamond, 1850 )

        Diamond ->
            Just ( Master, 2050 )

        Master ->
            Nothing


tierLabel : Tier -> String
tierLabel tier =
    case tier of
        Unranked ->
            "Unranked"

        Bronze ->
            "Bronze"

        Silver ->
            "Silver"

        Gold ->
            "Gold"

        Platinum ->
            "Platinum"

        Diamond ->
            "Diamond"

        Master ->
            "Master"


{-| Expected score of `a` against `b`, both sure of their rating.
-}
expected : Float -> Float -> Float
expected a b =
    1 / (1 + 10 ^ ((b - a) / 400))


{-| `first` scored `firstScore` (1 win, 0.5 draw, 0 loss) against `second`.
Both are rated from their values before the game.
-}
updatePair : Rating -> Rating -> Float -> ( Rating, Rating )
updatePair first second firstScore =
    ( updateSingle first second firstScore
    , updateSingle second first (1 - firstScore)
    )


updateSingle : Rating -> Rating -> Float -> Rating
updateSingle rating opponent score =
    let
        mean =
            (rating.value - 1500) / scale

        deviation =
            rating.deviation / scale

        opponentMean =
            (opponent.value - 1500) / scale

        opponentDeviation =
            opponent.deviation / scale

        impact =
            1 / sqrt (1 + 3 * square opponentDeviation / square pi)

        expectedScore =
            1 / (1 + e ^ (-impact * (mean - opponentMean)))

        variance =
            1 / (square impact * expectedScore * (1 - expectedScore))

        scoreDifference =
            impact * (score - expectedScore)

        volatility =
            updatedVolatility deviation rating.volatility variance (variance * scoreDifference)

        preRatingDeviation =
            sqrt (square deviation + square volatility)

        nextDeviation =
            1 / sqrt (1 / square preRatingDeviation + 1 / variance)

        nextMean =
            mean + square nextDeviation * scoreDifference
    in
    { value = max ratingFloor (1500 + scale * nextMean)
    , deviation = scale * nextDeviation
    , volatility = volatility
    }


updatedVolatility : Float -> Float -> Float -> Float -> Float
updatedVolatility deviation volatility variance improvement =
    let
        alpha =
            logBase e (square volatility)

        objective x =
            let
                exponential =
                    e ^ x

                denominator =
                    square deviation + variance + exponential
            in
            exponential
                * (square improvement - square deviation - variance - exponential)
                / (2 * square denominator)
                - (x - alpha)
                / square tau

        lowerBound =
            if square improvement > square deviation + variance then
                logBase e (square improvement - square deviation - variance)

            else
                findLowerBound objective alpha 1

        root =
            solve 0 objective alpha lowerBound (objective alpha) (objective lowerBound)
    in
    e ^ (root / 2)


findLowerBound : (Float -> Float) -> Float -> Int -> Float
findLowerBound objective alpha step =
    let
        candidate =
            alpha - toFloat step * tau
    in
    if objective candidate >= 0 || step > 60 then
        candidate

    else
        findLowerBound objective alpha (step + 1)


{-| Illinois regula falsi, as in Glickman's paper. The step guard only exists
so a pathological input can never hang the backend.
-}
solve : Int -> (Float -> Float) -> Float -> Float -> Float -> Float -> Float
solve steps objective a b objectiveA objectiveB =
    if abs (b - a) <= convergence || steps > 100 then
        a

    else
        let
            c =
                a + (a - b) * objectiveA / (objectiveB - objectiveA)

            objectiveC =
                objective c
        in
        if objectiveC * objectiveB <= 0 then
            solve (steps + 1) objective b c objectiveB objectiveC

        else
            solve (steps + 1) objective a c (objectiveA / 2) objectiveC


square : Float -> Float
square x =
    x * x


scale : Float
scale =
    173.7178


tau : Float
tau =
    0.5


convergence : Float
convergence =
    0.000001


ratingFloor : Float
ratingFloor =
    600
