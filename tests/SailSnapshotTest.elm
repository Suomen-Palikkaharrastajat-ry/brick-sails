module SailSnapshotTest exposing (suite)

{-| The voyage capture and restore of `Pages.Sail` (`captureSnapshot`,
`restoreSnapshot`): a voyage saved as a `VoyageSnapshot` comes back on a
fresh start of the same course with the boat, hull, sail and progress as they
were, a wrecked or finished voyage is not saved, another course's snapshot is
ignored, and out-of-range values are clamped.
-}

import Expect exposing (Expectation)
import I18n
import Math.Vector3 as Vec3
import Pages.Sail as Sail exposing (SailModel)
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.Difficulty exposing (Difficulty(..))
import Sails.Hull as Hull
import Sails.Trading as Trading
import Sails.VoyageSnapshot exposing (VoyageSnapshot)
import Test exposing (Test, describe, test)


fresh : SailModel
fresh =
    Sail.initSail I18n.En Boats.default Archipelago.defaultCourse True Nothing { available = False, enabled = False } 1280 720


near : Float -> Float -> Expectation
near expected actual =
    Expect.within (Expect.Absolute 1.0e-9) expected actual


withHealth : Float -> SailModel -> SailModel
withHealth health model =
    let
        hull =
            model.hull
    in
    { model | hull = { hull | health = health } }


sample : VoyageSnapshot
sample =
    { courseId = Archipelago.defaultCourse.id
    , simTime = 812.375
    , x = -143.25
    , y = 0.5
    , z = 67.0625
    , heading = 123.456
    , speed = 7.25
    , hullHealth = 64.5
    , sailLevel = 2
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
    describe "Pages.Sail snapshots"
        [ test "a captured voyage restores onto a fresh start with the same boat, hull, sail and progress" <|
            \_ ->
                let
                    restored =
                        Sail.restoreSnapshot sample fresh

                    position =
                        Vec3.toRecord restored.state.position
                in
                Expect.all
                    [ \_ -> Expect.equal True (sample.heading /= fresh.state.heading)
                    , \_ -> near sample.simTime restored.simTime
                    , \_ -> Expect.all [ \_ -> near sample.x position.x, \_ -> near sample.y position.y, \_ -> near sample.z position.z ] ()
                    , \_ -> near sample.heading restored.state.heading
                    , \_ -> near sample.speed restored.state.speed
                    , \_ -> near sample.hullHealth restored.hull.health
                    , \_ -> Expect.equal sample.sailLevel restored.sailLevel
                    , \_ -> Expect.equal sample.anchored restored.anchored
                    , \_ -> Expect.equal sample.harboursVisited restored.progress.harboursVisited
                    , \_ -> near sample.elapsedSeconds restored.progress.elapsedSeconds
                    , \_ -> Expect.equal sample.treasureFound restored.progress.treasureFound
                    , \_ -> Expect.equal sample.shipsSunk restored.progress.shipsSunk
                    , \_ -> Expect.equal sample.coins restored.progress.coins
                    , \_ -> Expect.equal (Just sample) (Sail.captureSnapshot restored)
                    ]
                    ()
        , test "a wrecked hull is not captured" <|
            \_ ->
                Expect.equal Nothing (Sail.captureSnapshot (withHealth 0 fresh))
        , test "a snapshot of another course leaves the model unchanged" <|
            \_ ->
                let
                    restored =
                        Sail.restoreSnapshot { sample | courseId = "another-course" } fresh
                in
                Expect.all
                    [ \_ -> Expect.equal (Sail.captureSnapshot fresh) (Sail.captureSnapshot restored)
                    , \_ -> near fresh.hull.health restored.hull.health
                    , \_ -> Expect.equal fresh.sailLevel restored.sailLevel
                    , \_ -> Expect.equal fresh.progress.harboursVisited restored.progress.harboursVisited
                    ]
                    ()
        , test "out-of-range hull health and sail level are clamped without a crash" <|
            \_ ->
                let
                    high =
                        Sail.restoreSnapshot { sample | hullHealth = 999, sailLevel = 42 } fresh

                    low =
                        Sail.restoreSnapshot { sample | hullHealth = -5, sailLevel = -3 } fresh
                in
                Expect.all
                    [ \_ -> near Hull.maxHealth high.hull.health
                    , \_ -> Expect.equal 4 high.sailLevel
                    , \_ -> near 0 low.hull.health
                    , \_ -> Expect.equal 0 low.sailLevel
                    ]
                    ()
        ]
