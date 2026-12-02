module SavedGameTest exposing (suite)

{-| A saved game (`Sails.SavedGame`) reads back equal after its JSON round
trip, and text that is not a saved game is not read as one.
-}

import Expect
import Sails.Difficulty exposing (Difficulty(..))
import Sails.SavedGame as SavedGame
import Sails.Trading as Trading
import Sails.VoyageSnapshot exposing (VoyageSnapshot)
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
    , builtPlots = []
    , trading = Trading.empty
    }


suite : Test
suite =
    describe "Sails.SavedGame"
        [ test "a saved game reads back equal after a JSON round trip" <|
            \_ ->
                let
                    saved =
                        { mapHash = "#map=4f2a", snapshot = sample }
                in
                SavedGame.fromJsonString (SavedGame.toJsonString saved)
                    |> Expect.equal (Just saved)
        , test "text that is not a saved game is not read as one" <|
            \_ ->
                Expect.all
                    [ \_ -> SavedGame.fromJsonString "" |> Expect.equal Nothing
                    , \_ -> SavedGame.fromJsonString "{}" |> Expect.equal Nothing
                    , \_ -> SavedGame.fromJsonString "{\"mapHash\":\"#map=1\",\"snapshot\":\"garbage\"}" |> Expect.equal Nothing
                    ]
                    ()
        ]
