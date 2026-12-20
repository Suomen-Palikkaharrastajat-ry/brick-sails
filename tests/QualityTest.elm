module QualityTest exposing (suite)

{-| Unit tests for `Sails.Quality`: 3-tier budgets, boot selection, and
proactive hitch / low-scale step-down monitoring.
-}

import Expect
import Game.Quality exposing (QualityMode(..), QualityTier(..))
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
        , test "modeToString and modeFromString round-trip all modes" <|
            \_ ->
                [ Auto, Fixed High, Fixed Balanced, Fixed Low ]
                    |> List.map (Quality.modeToString >> Quality.modeFromString)
                    |> Expect.equal [ Just Auto, Just (Fixed High), Just (Fixed Balanced), Just (Fixed Low) ]
        , test "resolveTier allows Fixed High on mobile while safeMode still forces Low" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal High (Quality.resolveTier { safeMode = False, isMobile = True, mode = Fixed High, autoTier = Just Low })
                    , \_ -> Expect.equal Balanced (Quality.resolveTier { safeMode = False, isMobile = True, mode = Auto, autoTier = Just High })
                    , \_ -> Expect.equal Low (Quality.resolveTier { safeMode = True, isMobile = False, mode = Fixed High, autoTier = Just High })
                    ]
                    ()
        , test "FrameMonitor decays hitches after 6 seconds of clean frames" <|
            \_ ->
                let
                    after4Hitches =
                        List.foldl (\_ m -> Tuple.first (Quality.recordFrame 95 1.0 m)) Quality.initMonitor (List.range 1 4)

                    afterClean =
                        List.foldl (\_ m -> Tuple.first (Quality.recordFrame 16 1.0 m)) after4Hitches (List.range 1 400)

                    ( _, triggered ) =
                        Quality.recordFrame 95 1.0 afterClean
                in
                Expect.all
                    [ \_ -> Expect.equal 3 afterClean.hitches
                    , \_ -> Expect.equal False triggered
                    ]
                    ()
        , test "FrameMonitor steps down only after 12 s at <= 0.65 render scale" <|
            \_ ->
                let
                    runFrames count scale =
                        List.foldl
                            (\_ ( m, anyHit ) ->
                                let
                                    ( nextM, hit ) =
                                        Quality.recordFrame 25 scale m
                                in
                                ( nextM, anyHit || hit )
                            )
                            ( Quality.initMonitor, False )
                            (List.range 1 count)
                in
                Expect.all
                    -- 200 * 25 ms = 5.0 s at 0.60 -> should NOT trigger
                    [ \_ -> Expect.equal False (Tuple.second (runFrames 200 0.6))

                    -- 500 * 25 ms = 12.5 s at 0.60 -> DOES trigger
                    , \_ -> Expect.equal True (Tuple.second (runFrames 500 0.6))

                    -- 600 * 25 ms = 15.0 s at 0.70 -> should NOT trigger
                    , \_ -> Expect.equal False (Tuple.second (runFrames 600 0.7))
                    ]
                    ()
        ]
