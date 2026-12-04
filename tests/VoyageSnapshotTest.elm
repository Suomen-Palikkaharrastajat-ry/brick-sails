module VoyageSnapshotTest exposing (suite)

{-| The voyage snapshot codec (`Sails.VoyageSnapshot`): a snapshot survives a
round trip through JSON with its non-integer numbers intact, and text that is
garbage, misses a field, names another schema version or another difficulty
reads back as `Nothing`.
-}

import Expect
import Sails.Difficulty exposing (Difficulty(..))
import Sails.Trading as Trading
import Sails.VoyageSnapshot as VoyageSnapshot exposing (VoyageSnapshot)
import Test exposing (Test, describe, test)


sample : VoyageSnapshot
sample =
    { courseId = "map-4f2a"
    , simTime = 812.375
    , x = -143.25
    , y = 0.5
    , z = 67.0625
    , heading = 123.456
    , speed = 7.25
    , hullHealth = 64.5
    , sailLevel = 3
    , anchored = False
    , harboursVisited = [ 0, 2 ]
    , elapsedSeconds = 301.125
    , treasureFound = [ 1, 4 ]
    , shipsSunk = 2
    , coins = 42
    , difficulty = FewHostile
    , builtPlots = [ { plotId = "plot-0-0", ldraw = "1 4 0 0 0 1 0 0 0 1 0 0 0 1 3001.dat" } ]
    , trading = { cargo = { timber = 2, spice = 1, fish = 0, stone = 3 }, lots = [] }
    }


suite : Test
suite =
    describe "Sails.VoyageSnapshot"
        [ test "a snapshot reads back equal after a JSON round trip" <|
            \_ ->
                VoyageSnapshot.fromJsonString (VoyageSnapshot.toJsonString sample)
                    |> Expect.equal (Just sample)
        , test "a snapshot with an anchored boat and no progress also round trips" <|
            \_ ->
                let
                    anchoredAtStart =
                        { sample
                            | anchored = True
                            , harboursVisited = []
                            , treasureFound = []
                            , shipsSunk = 0
                            , coins = 0
                            , difficulty = NoNpcs
                        }
                in
                VoyageSnapshot.fromJsonString (VoyageSnapshot.toJsonString anchoredAtStart)
                    |> Expect.equal (Just anchoredAtStart)
        , test "non-integer numbers survive the round trip" <|
            \_ ->
                case VoyageSnapshot.fromJsonString (VoyageSnapshot.toJsonString sample) of
                    Just back ->
                        Expect.all
                            [ \b -> b.heading |> Expect.within (Expect.Absolute 1.0e-9) 123.456
                            , \b -> b.speed |> Expect.within (Expect.Absolute 1.0e-9) 7.25
                            , \b -> b.simTime |> Expect.within (Expect.Absolute 1.0e-9) 812.375
                            , \b -> b.harboursVisited |> Expect.equal [ 0, 2 ]
                            ]
                            back

                    Nothing ->
                        Expect.fail "the snapshot did not decode"
        , test "a different schema version reads back as Nothing" <|
            \_ ->
                VoyageSnapshot.toJsonString sample
                    |> String.replace "\"version\":3" "\"version\":99"
                    |> VoyageSnapshot.fromJsonString
                    |> Expect.equal Nothing
        , test "a v2 snapshot decodes with empty builtPlots and empty trading" <|
            \_ ->
                let
                    v2Json =
                        "{\"version\":2,\"courseId\":\"map-4f2a\",\"simTime\":812.375,\"position\":{\"x\":-143.25,\"y\":0.5,\"z\":67.0625},\"heading\":123.456,\"speed\":7.25,\"hullHealth\":64.5,\"sailLevel\":3,\"anchored\":false,\"harboursVisited\":[0,2],\"elapsedSeconds\":301.125,\"treasureFound\":[1,4],\"shipsSunk\":2,\"coins\":42,\"difficulty\":\"few-hostile\"}"
                in
                VoyageSnapshot.fromJsonString v2Json
                    |> Expect.equal
                        (Just
                            { sample
                                | builtPlots = []
                                , trading = Trading.empty
                            }
                        )
        , test "garbage text reads back as Nothing" <|
            \_ ->
                VoyageSnapshot.fromJsonString "{ this is not json"
                    |> Expect.equal Nothing
        , test "JSON that is not a snapshot reads back as Nothing" <|
            \_ ->
                VoyageSnapshot.fromJsonString "[1, 2, 3]"
                    |> Expect.equal Nothing
        , test "a snapshot missing a field reads back as Nothing" <|
            \_ ->
                let
                    text =
                        VoyageSnapshot.toJsonString sample

                    withoutCoins =
                        String.replace "\"coins\":42," "" text
                in
                Expect.all
                    [ \t -> t |> Expect.notEqual text
                    , \t -> VoyageSnapshot.fromJsonString t |> Expect.equal Nothing
                    ]
                    withoutCoins
        , test "an unknown difficulty reads back as Nothing" <|
            \_ ->
                VoyageSnapshot.toJsonString sample
                    |> String.replace "\"difficulty\":\"few-hostile\"" "\"difficulty\":\"chaos\""
                    |> VoyageSnapshot.fromJsonString
                    |> Expect.equal Nothing
        ]
