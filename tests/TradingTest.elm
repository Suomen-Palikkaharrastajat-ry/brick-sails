module TradingTest exposing (suite)

{-| Unit tests for `Sails.Trading` and `Sails.Physics.harbourAt`:
deterministic per-harbour markets, buy/sell coin & capacity bounds,
`defaultOffer` priority, and `harbourAt` radius detection.
-}

import Expect
import Math.Vector3 as Vec3
import Sails.Archipelago as Archipelago
import Sails.Physics as Physics
import Sails.Trading as Trading exposing (Good(..), Offer(..))
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Sails.Trading"
        [ test "goodId and goodFromId round-trip all goods" <|
            \_ ->
                Trading.allGoods
                    |> List.map (\g -> Trading.goodFromId (Trading.goodId g))
                    |> Expect.equal (List.map Just Trading.allGoods)
        , test "goodFromId returns Nothing for unknown id" <|
            \_ ->
                Trading.goodFromId "gold"
                    |> Expect.equal Nothing
        , test "harbourMarket is deterministic for the same seed and harbour" <|
            \_ ->
                Trading.harbourMarket 42 1
                    |> Expect.equal (Trading.harbourMarket 42 1)
        , test "local export is cheap (4-6) and other goods sell higher (10-14)" <|
            \_ ->
                let
                    market =
                        Trading.harbourMarket 7 0

                    exportBuy =
                        Trading.buyPrice 7 0 market.export

                    otherSells =
                        Trading.allGoods
                            |> List.filter (\g -> g /= market.export)
                            |> List.map (Trading.sellPrice 7 0)
                in
                Expect.all
                    [ \_ -> Expect.atLeast 4 exportBuy
                    , \_ -> Expect.atMost 6 exportBuy
                    , \_ ->
                        List.all (\p -> p >= 10 && p <= 14) otherSells
                            |> Expect.equal True
                    ]
                    ()
        , test "neighbouring harbours have different exports and profitable trade" <|
            \_ ->
                let
                    e0 =
                        Trading.exportGood 13 0

                    e1 =
                        Trading.exportGood 13 1

                    buyAt0 =
                        Trading.buyPrice 13 0 e0

                    sellAt1 =
                        Trading.sellPrice 13 1 e0
                in
                Expect.all
                    [ \_ -> Expect.notEqual e0 e1
                    , \_ -> Expect.greaterThan buyAt0 sellAt1
                    ]
                    ()
        , test "buy deducts coins and increments cargo, respecting coin and capacity bounds" <|
            \_ ->
                let
                    good =
                        Trading.exportGood 5 0

                    price =
                        Trading.buyPrice 5 0 good
                in
                case Trading.buy 5 0 good Trading.empty price of
                    Nothing ->
                        Expect.fail "expected buy with exact coins to succeed"

                    Just ( s1, c1 ) ->
                        let
                            fillHold st =
                                List.foldl
                                    (\_ acc ->
                                        Trading.buy 5 0 good acc 100
                                            |> Maybe.map Tuple.first
                                            |> Maybe.withDefault acc
                                    )
                                    st
                                    (List.range 1 Trading.capacity)

                            full =
                                fillHold Trading.empty
                        in
                        Expect.all
                            [ \_ -> Expect.equal 0 c1
                            , \_ -> Expect.equal 1 (Trading.totalCargo s1)
                            , \_ -> Expect.equal 1 (Trading.countOf good s1)
                            , \_ ->
                                Trading.buy 5 0 good Trading.empty (price - 1)
                                    |> Expect.equal Nothing
                            , \_ ->
                                Trading.buy 5 0 good full 100
                                    |> Expect.equal Nothing
                            ]
                            ()
        , test "sell adds coins and decrements cargo, failing when none carried" <|
            \_ ->
                let
                    good =
                        Trading.exportGood 5 0

                    s1 =
                        Trading.buy 5 0 good Trading.empty 20
                            |> Maybe.map Tuple.first
                            |> Maybe.withDefault Trading.empty

                    expectedSell =
                        Trading.sellPrice 5 1 good
                in
                Expect.all
                    [ \_ ->
                        Trading.sell 5 1 good Trading.empty 10
                            |> Expect.equal Nothing
                    , \_ ->
                        case Trading.sell 5 1 good s1 10 of
                            Nothing ->
                                Expect.fail "expected sell of carried good to succeed"

                            Just ( s2, c2 ) ->
                                Expect.all
                                    [ \_ -> Expect.equal (10 + expectedSell) c2
                                    , \_ -> Expect.equal 0 (Trading.totalCargo s2)
                                    ]
                                    ()
                    ]
                    ()
        , test "defaultOffer prioritises selling profitable cargo, then buying export, then Close" <|
            \_ ->
                let
                    export0 =
                        Trading.exportGood 9 0

                    export1 =
                        Trading.exportGood 9 1

                    export0Price =
                        Trading.buyPrice 9 0 export0

                    carryExport1 =
                        Trading.buy 9 1 export1 Trading.empty 50
                            |> Maybe.map Tuple.first
                            |> Maybe.withDefault Trading.empty

                    fullOfExport0 =
                        List.foldl
                            (\_ acc ->
                                Trading.buy 9 0 export0 acc 100
                                    |> Maybe.map Tuple.first
                                    |> Maybe.withDefault acc
                            )
                            Trading.empty
                            (List.range 1 Trading.capacity)
                in
                Expect.all
                    [ \_ ->
                        Trading.defaultOffer 9 0 carryExport1 0
                            |> Expect.equal (Sell export1 (Trading.sellPrice 9 0 export1))
                    , \_ ->
                        Trading.defaultOffer 9 0 Trading.empty export0Price
                            |> Expect.equal (Buy export0 export0Price)
                    , \_ ->
                        Trading.defaultOffer 9 0 fullOfExport0 100
                            |> Expect.equal Close
                    , \_ ->
                        Trading.defaultOffer 9 0 Trading.empty (export0Price - 1)
                            |> Expect.equal Close
                    ]
                    ()
        , test "Physics.harbourAt detects boat inside any harbour radius" <|
            \_ ->
                let
                    course =
                        Archipelago.defaultCourse

                    baseState =
                        Physics.initSailingState course
                in
                case course.waypoints of
                    [] ->
                        Expect.fail "defaultCourse has no waypoints"

                    wp :: _ ->
                        let
                            insideState =
                                { baseState | position = wp.position }

                            farState =
                                { baseState | position = Vec3.vec3 99999 0 99999 }
                        in
                        Expect.all
                            [ \_ ->
                                Physics.harbourAt course insideState
                                    |> Maybe.map .index
                                    |> Expect.equal (Just wp.index)
                            , \_ ->
                                Physics.harbourAt course farState
                                    |> Expect.equal Nothing
                            ]
                            ()
        ]
