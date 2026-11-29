module FrameGuardTest exposing (suite)

{-| The canvas resolution guard (`Sails.FrameGuard`): full size at speed,
a step down after sustained slow frames, back up after sustained fast ones.
-}

import Expect
import Sails.FrameGuard as FrameGuard exposing (FrameGuard)
import Test exposing (Test, describe, test)


frames : Int -> Float -> FrameGuard -> FrameGuard
frames n dtMs guard =
    List.foldl (\_ g -> FrameGuard.record dtMs g) guard (List.range 1 n)


suite : Test
suite =
    describe "Sails.FrameGuard"
        [ test "60 fps keeps the full canvas size" <|
            \_ ->
                FrameGuard.init
                    |> frames 600 (1000 / 60)
                    |> (\g -> FrameGuard.scaled g 1280)
                    |> Expect.equal 1280
        , test "a 30 Hz power-saving cap does not count as slow" <|
            \_ ->
                FrameGuard.init
                    |> frames 300 (1000 / 30)
                    |> .scale
                    |> Expect.equal 1
        , test "sustained slow frames step the canvas down" <|
            \_ ->
                FrameGuard.init
                    |> frames 120 50
                    |> .scale
                    |> Expect.lessThan 1
        , test "the scale never goes below the floor" <|
            \_ ->
                FrameGuard.init
                    |> frames 3000 60
                    |> .scale
                    |> Expect.atLeast FrameGuard.minRenderScale
        , test "long hitches are not counted" <|
            \_ ->
                FrameGuard.init
                    |> frames 100 1000
                    |> Expect.equal FrameGuard.init
        , test "fast frames step back up to full size" <|
            \_ ->
                FrameGuard.init
                    |> frames 120 50
                    |> frames 3000 (1000 / 60)
                    |> .scale
                    |> Expect.within (Expect.Absolute 1.0e-9) 1
        , test "a limited guard (the safe mode after a crash) starts at its ceiling" <|
            \_ ->
                FrameGuard.init
                    |> FrameGuard.limit FrameGuard.safeModeScale
                    |> (\g -> FrameGuard.scaled g 1000)
                    |> Expect.equal (round (1000 * FrameGuard.safeModeScale))
        , test "fast frames never step a limited guard above its ceiling" <|
            \_ ->
                FrameGuard.init
                    |> FrameGuard.limit FrameGuard.safeModeScale
                    |> frames 3000 (1000 / 60)
                    |> .scale
                    |> Expect.within (Expect.Absolute 1.0e-9) FrameGuard.safeModeScale
        , test "a limited guard still steps down on slow frames, and back up to the ceiling" <|
            \_ ->
                let
                    slowed =
                        FrameGuard.init
                            |> FrameGuard.limit FrameGuard.safeModeScale
                            |> frames 120 50
                in
                Expect.all
                    [ \g -> g.scale |> Expect.lessThan FrameGuard.safeModeScale
                    , \g -> frames 3000 (1000 / 60) g |> .scale |> Expect.within (Expect.Absolute 1.0e-9) FrameGuard.safeModeScale
                    ]
                    slowed
        , test "the ceiling is kept between the floor and full size" <|
            \_ ->
                Expect.all
                    [ \_ -> (FrameGuard.limit 0.1 FrameGuard.init).ceiling |> Expect.within (Expect.Absolute 1.0e-9) FrameGuard.minRenderScale
                    , \_ -> (FrameGuard.limit 3 FrameGuard.init).scale |> Expect.within (Expect.Absolute 1.0e-9) 1
                    ]
                    ()
        ]
