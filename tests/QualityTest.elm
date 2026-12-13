module QualityTest exposing (suite)

{-| Unit tests for `Sails.Quality`: 3-tier budgets, boot selection, and
proactive hitch / low-scale step-down monitoring.
-}

import Expect
import Game.Quality exposing (QualityTier(..))
import Sails.Quality as Quality
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Sails.Quality"
        [ test "toString and fromString round-trip all tiers" <|
            \_ ->
                [ High, Balanced, Low ]
                    |> List.map (Quality.toString >> Quality.fromString)
                    |> Expect.equal [ Just High, Just Balanced, Just Low ]
        , test "safeMode forces Low regardless of detected tier" <|
            \_ ->
                Quality.initialTier { safeMode = True, isMobile = False, detected = Just High }
                    |> Expect.equal Low
        , test "mobile viewport caps detected High to Balanced" <|
            \_ ->
                Quality.initialTier { safeMode = False, isMobile = True, detected = Just High }
                    |> Expect.equal Balanced
        , test "stepDown steps High -> Balanced -> Low -> Low" <|
            \_ ->
                [ Quality.stepDown High, Quality.stepDown Balanced, Quality.stepDown Low ]
                    |> Expect.equal [ Balanced, Low, Low ]
        , test "tiers scale resource budgets monotonically downward" <|
            \_ ->
                let
                    h =
                        Quality.settings High

                    b =
                        Quality.settings Balanced

                    l =
                        Quality.settings Low
                in
                Expect.all
                    [ \_ -> Expect.greaterThan b.fogFarScale h.fogFarScale
                    , \_ -> Expect.greaterThan l.fogFarScale b.fogFarScale
                    , \_ -> Expect.greaterThan b.waterGrid h.waterGrid
                    , \_ -> Expect.greaterThan l.waterGrid b.waterGrid
                    , \_ -> Expect.greaterThan b.nearDressingDist h.nearDressingDist
                    , \_ -> Expect.greaterThan l.nearDressingDist b.nearDressingDist
                    , \_ -> Expect.equal True h.edgeShader
                    , \_ -> Expect.equal False b.edgeShader
                    , \_ -> Expect.equal False l.edgeShader
                    ]
                    ()
        , test "FrameMonitor steps down after repeated frame hitches (> 80 ms)" <|
            \_ ->
                let
                    ( _, triggered ) =
                        List.foldl
                            (\_ ( m, anyHit ) ->
                                let
                                    ( nextM, hit ) =
                                        Quality.recordFrame 95 1.0 m
                                in
                                ( nextM, anyHit || hit )
                            )
                            ( Quality.initMonitor, False )
                            (List.range 1 5)
                in
                Expect.equal True triggered
        , test "FrameMonitor ignores background-tab spikes (> 250 ms)" <|
            \_ ->
                let
                    ( _, triggered ) =
                        List.foldl
                            (\_ ( m, anyHit ) ->
                                let
                                    ( nextM, hit ) =
                                        Quality.recordFrame 1000 1.0 m
                                in
                                ( nextM, anyHit || hit )
                            )
                            ( Quality.initMonitor, False )
                            (List.range 1 10)
                in
                Expect.equal False triggered
        , test "FrameMonitor steps down after sustained low render scale (<= 0.70)" <|
            \_ ->
                let
                    -- 200 frames at 25 ms = 5.0 s (> 4.0 s window) at scale 0.65
                    ( _, triggered ) =
                        List.foldl
                            (\_ ( m, anyHit ) ->
                                let
                                    ( nextM, hit ) =
                                        Quality.recordFrame 25 0.65 m
                                in
                                ( nextM, anyHit || hit )
                            )
                            ( Quality.initMonitor, False )
                            (List.range 1 200)
                in
                Expect.equal True triggered
        ]
