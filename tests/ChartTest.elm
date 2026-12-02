module ChartTest exposing (suite)

{-| Tests for `Sails.Chart`: verifies that generated archipelago maps produce
island silhouettes, pier ticks, route legs, and a uniform-aspect SVG chart.
-}

import Expect
import Game.MapParams as MapParams
import Html.Attributes as Attr
import Sails.Archipelago as Archipelago
import Sails.Chart as Chart
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector


suite : Test
suite =
    describe "Sails.Chart"
        [ test "fromMap captures all archipelago islands, non-empty silhouettes, piers, and route points" <|
            \_ ->
                let
                    arch =
                        Archipelago.generate Archipelago.defaultMap

                    chart =
                        Chart.fromMap Archipelago.defaultMap

                    pierCount =
                        chart.islands |> List.map (.piers >> List.length) |> List.sum
                in
                Expect.all
                    [ \_ -> Expect.equal (List.length arch.islands) (List.length chart.islands)
                    , \_ -> Expect.equal True (List.all (\s -> not (List.isEmpty s.rects)) chart.islands)
                    , \_ -> Expect.greaterThan 0 pierCount
                    , \_ -> Expect.greaterThan 2 (List.length chart.routePoints)
                    , \_ -> Expect.greaterThan chart.bounds.minX chart.bounds.maxX
                    , \_ -> Expect.greaterThan chart.bounds.minZ chart.bounds.maxZ
                    ]
                    ()
        , test "view renders an accessible SVG chart with island rects and route legs" <|
            \_ ->
                let
                    chart =
                        Chart.fromMap Archipelago.defaultMap
                in
                Chart.view "Archipelago nautical chart" chart
                    |> Query.fromHtml
                    |> Expect.all
                        [ Query.has [ Selector.attribute (Attr.attribute "data-testid" "track-nautical-chart") ]
                        , Query.has [ Selector.attribute (Attr.attribute "role" "img") ]
                        , Query.has [ Selector.attribute (Attr.attribute "aria-label" "Archipelago nautical chart") ]
                        , Query.has [ Selector.tag "rect" ]
                        , Query.has [ Selector.tag "line" ]
                        , Query.has [ Selector.tag "circle" ]
                        ]
        , test "different MapParams seeds produce distinct charts" <|
            \_ ->
                let
                    c1 =
                        Chart.fromMap { biome = MapParams.Desert, season = MapParams.Summer, weather = MapParams.Storm, seed = 1 }

                    c2 =
                        Chart.fromMap { biome = MapParams.Boreal, season = MapParams.Winter, weather = MapParams.Clear, seed = 7 }
                in
                Expect.notEqual c1.bounds c2.bounds
        ]
