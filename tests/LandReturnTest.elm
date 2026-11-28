module LandReturnTest exposing (suite)

{-| The land party's walks between the ship and the island
(`Sails.LandParty` and `Pages.Sail`): landing, it walks from the ship's side
(`LandParty.shoreEdge`) up to the landing site in `LandParty.landingSeconds`
at a steady pace on the island's ground; called back on foot, it walks to
the ship's side at `LandParty.walkSpeed` (distance / 2.5 m/s) and boards.
The ship stays put throughout, input is ignored on both walks, a wreck puts
the party aboard at once, and `ReturnToShip` does nothing while landing.
-}

import Expect
import I18n exposing (Language(..))
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Pages.Sail as Sail exposing (SailModel, SailMsg(..))
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.HUD exposing (Side(..))
import Sails.IslandMesh as IslandMesh
import Sails.LandParty as LandParty exposing (Party(..), Stage(..))
import Sails.Physics as Physics
import Sails.Types exposing (Island, IslandRole(..))
import Test exposing (Test, describe, test)


fresh : SailModel
fresh =
    Sail.initSail En Boats.default Archipelago.defaultCourse True Nothing Nothing { available = False, enabled = False } 800 600


besideIsland : Island -> Vec3
besideIsland isl =
    vec3 (isl.x + isl.radius + Physics.boatRadius + 2) 0 isl.z


landable : ( Int, Island )
landable =
    fresh.course.islands
        |> List.indexedMap Tuple.pair
        |> List.filter
            (\( i, isl ) ->
                isl.role
                    /= Skerry
                    && (LandParty.nearestIsland fresh.course.islands (besideIsland isl) |> Maybe.map Tuple.first)
                    == Just i
            )
        |> List.head
        |> Maybe.withDefault ( 0, { x = 0, z = 0, radius = 1, height = 1, role = HarbourIsle } )


island : Island
island =
    Tuple.second landable


ground : LandParty.Ground
ground =
    fresh.islandMeshes
        |> List.drop (Tuple.first landable)
        |> List.head
        |> Maybe.map LandParty.groundOf
        |> Maybe.withDefault { island = island, obstacles = [] }


apply : List SailMsg -> SailModel -> SailModel
apply msgs m =
    List.foldl (\msg x -> Tuple.first (Sail.update msg x)) m msgs


{-| `s` seconds of 20 ms frames.
-}
seconds : Float -> List SailMsg
seconds s =
    List.repeat (round (s * 50)) (Tick 20)


anchoredBeside : SailModel
anchoredBeside =
    let
        state =
            fresh.state
    in
    { fresh
        | state = { state | position = besideIsland island, speed = 0 }
        , anchored = True
        , cannonCooldown = 0
    }


landing : SailModel
landing =
    apply [ LandParty ] anchoredBeside


{-| On foot, and walked 1 s inland and turned a little, away from the
landing site.
-}
wandered : SailModel
wandered =
    apply (seconds 1.6 ++ KeyDown "KeyW" :: KeyDown "KeyA" :: seconds 1 ++ [ KeyUp "KeyW", KeyUp "KeyA" ]) landing


returning : SailModel
returning =
    apply [ ReturnToShip ] wandered


shoreOf : SailModel -> Maybe LandParty.Shore
shoreOf m =
    case m.landParty of
        Ashore shore ->
            Just shore

        Aboard ->
            Nothing


still : LandParty.Input
still =
    { forward = False, back = False, turn = 0 }


startShore : LandParty.Shore
startShore =
    shoreOf landing
        |> Maybe.withDefault
            { island = 0
            , stage = Landing
            , position = vec3 0 0 0
            , heading = 0
            , speed = 0
            , landingSpot = vec3 0 0 0
            , sinceLanded = 0
            , landFrom = vec3 0 0 0
            , returnTo = vec3 0 0 0
            }


flat : Vec3 -> Vec3 -> Float
flat a b =
    sqrt ((Vec3.getX a - Vec3.getX b) ^ 2 + (Vec3.getZ a - Vec3.getZ b) ^ 2)


fromCentre : Vec3 -> Float
fromCentre p =
    sqrt ((Vec3.getX p - island.x) ^ 2 + (Vec3.getZ p - island.z) ^ 2)


{-| The ship's place on the water (X, Z: the sea lifts it) and heading.
-}
ship : SailModel -> ( Float, Float, Float )
ship m =
    ( Vec3.getX m.state.position, Vec3.getZ m.state.position, m.state.heading )


{-| The shore after `n` steps of `dt` seconds with no input.
-}
steps : Int -> Float -> LandParty.Shore -> LandParty.Shore
steps n dt shore =
    List.foldl (\_ s -> LandParty.step dt still ground s) shore (List.range 1 n)


returnDistance : Float
returnDistance =
    shoreOf returning
        |> Maybe.map (\s -> flat s.position (LandParty.shoreEdge island returning.state.position))
        |> Maybe.withDefault 0


suite : Test
suite =
    describe "Land party walks to and from the ship"
        [ describe "Landing walk"
            [ test "the party steps off at the ship's side, the shore edge nearest the boat" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.equal (LandParty.shoreEdge island (besideIsland island)) startShore.landFrom
                        , \_ -> Expect.equal startShore.landFrom startShore.position
                        , \_ -> Expect.within (Expect.Absolute 1.0e-6) island.radius (fromCentre startShore.position)
                        , \_ -> Expect.equal (LandParty.landingSite island (besideIsland island)) startShore.landingSpot
                        , \_ -> Expect.equal Landing startShore.stage
                        ]
                        ()
            , test "halfway at 0.75 s, at the landing site at 1.5 s" <|
                \_ ->
                    let
                        half =
                            LandParty.step 0.75 still ground startShore

                        done =
                            LandParty.step 0.75 still ground half

                        mid =
                            Vec3.scale 0.5 (Vec3.add startShore.landFrom startShore.landingSpot)
                    in
                    Expect.all
                        [ \_ -> Expect.lessThan 1.0e-6 (flat mid half.position)
                        , \_ -> Expect.equal Landing half.stage
                        , \_ -> Expect.greaterThan 0.1 (flat half.position startShore.landingSpot)
                        , \_ -> Expect.lessThan 1.0e-9 (flat done.position startShore.landingSpot)
                        , \_ -> Expect.equal OnFoot done.stage
                        ]
                        ()
            , test "the party is not at the landing site until the walk is over" <|
                \_ ->
                    List.range 1 74
                        |> List.map (\n -> flat (steps n 0.02 startShore).position startShore.landingSpot)
                        |> List.all (\d -> d > 1.0e-3)
                        |> Expect.equal True
            , test "a steady pace: the share of the way is the share of the time" <|
                \_ ->
                    let
                        whole =
                            flat startShore.landFrom startShore.landingSpot
                    in
                    Expect.all
                        (List.map
                            (\n ->
                                \_ ->
                                    Expect.within (Expect.Absolute 1.0e-4)
                                        (whole * toFloat n / 75)
                                        (flat startShore.landFrom (steps n 0.02 startShore).position)
                            )
                            [ 10, 25, 50, 70 ]
                        )
                        ()
            , test "the figures' height follows the island's ground all along the walk" <|
                \_ ->
                    List.range 0 75
                        |> List.map (\n -> (steps n 0.02 startShore).position)
                        |> List.map (\p -> abs (Vec3.getY p - IslandMesh.groundHeight island (fromCentre p)))
                        |> List.maximum
                        |> Maybe.withDefault 1
                        |> Expect.atMost 1.0e-9
            , test "the party faces inland while landing" <|
                \_ ->
                    let
                        p =
                            startShore.landFrom

                        q =
                            startShore.landingSpot

                        along =
                            atan2 (Vec3.getZ p - Vec3.getZ q) (Vec3.getX q - Vec3.getX p) * 180 / pi
                    in
                    Expect.within (Expect.Absolute 1.0e-6) along (steps 30 0.02 startShore).heading
            , test "on the voyage the party reaches the landing site in about 1.5 s" <|
                \_ ->
                    let
                        at s =
                            shoreOf (apply (seconds s) landing)
                                |> Maybe.map (\sh -> flat sh.position startShore.landingSpot)
                                |> Maybe.withDefault (1 / 0)
                    in
                    ( at 0.7 > 0.1, at 1.54 < 1.0e-9 ) |> Expect.equal ( True, True )
            , test "input is ignored while landing" <|
                \_ ->
                    shoreOf (apply (KeyDown "KeyW" :: KeyDown "KeyA" :: Walk True :: seconds 1) landing)
                        |> Expect.equal (shoreOf (apply (seconds 1) landing))
            , test "the ship does not move during the landing" <|
                \_ -> ship (apply (seconds 2) landing) |> Expect.equal (ship anchoredBeside)
            , test "ReturnToShip does nothing while landing" <|
                \_ ->
                    let
                        midway =
                            apply (seconds 0.5) landing
                    in
                    Expect.all
                        [ \_ -> (apply [ ReturnToShip ] midway).landParty |> Expect.equal midway.landParty
                        , \_ -> shoreOf (apply (ReturnToShip :: seconds 1.2) midway) |> Maybe.map .stage |> Expect.equal (Just OnFoot)
                        ]
                        ()
            ]
        , describe "Return walk"
            [ test "ReturnToShip on foot sets off for the ship's side nearest the boat" <|
                \_ ->
                    shoreOf returning
                        |> Maybe.map (\s -> ( s.stage, s.returnTo ))
                        |> Expect.equal (Just ( Returning, LandParty.shoreEdge island returning.state.position ))
            , test "the walk back is a real one, longer than a frame" <|
                \_ -> Expect.greaterThan 1 returnDistance
            , test "the return takes distance / 2.5 m/s, then the party is aboard" <|
                \_ ->
                    let
                        t =
                            returnDistance / LandParty.walkSpeed
                    in
                    Expect.all
                        [ \_ -> shoreOf returning |> Maybe.map LandParty.returnSeconds |> Maybe.withDefault 0 |> Expect.within (Expect.Absolute 1.0e-9) t
                        , \_ -> shoreOf (apply (seconds (t - 0.06)) returning) |> Maybe.map .stage |> Expect.equal (Just Returning)
                        , \_ -> (apply (seconds (t + 0.06)) returning).landParty |> Expect.equal Aboard
                        ]
                        ()
            , test "LandParty.step walks back at the walking speed and stops at the ship's side" <|
                \_ ->
                    let
                        s0 =
                            Maybe.withDefault startShore (shoreOf returning)

                        frames =
                            ceiling (LandParty.returnSeconds s0 / 0.02)
                    in
                    Expect.all
                        [ \_ -> Expect.within (Expect.Absolute 1.0e-6) (0.02 * LandParty.walkSpeed) (flat s0.position (LandParty.step 0.02 still ground s0).position)
                        , \_ -> Expect.equal False (LandParty.returned (steps (frames - 1) 0.02 s0))
                        , \_ -> Expect.equal True (LandParty.returned (steps frames 0.02 s0))
                        ]
                        ()
            , test "the figures' height follows the island's ground on the way back" <|
                \_ ->
                    let
                        s0 =
                            Maybe.withDefault startShore (shoreOf returning)
                    in
                    List.range 1 (ceiling (LandParty.returnSeconds s0 / 0.02))
                        |> List.map (\n -> (steps n 0.02 s0).position)
                        |> List.map (\p -> abs (Vec3.getY p - IslandMesh.groundHeight island (fromCentre p)))
                        |> List.maximum
                        |> Maybe.withDefault 1
                        |> Expect.atMost 1.0e-9
            , test "input is ignored while returning" <|
                \_ ->
                    shoreOf (apply (KeyDown "KeyW" :: KeyDown "KeyD" :: seconds 0.5) returning)
                        |> Expect.equal (shoreOf (apply (seconds 0.5) returning))
            , test "the ship does not move during the return" <|
                \_ ->
                    Expect.all
                        [ \_ -> ship (apply (seconds 0.5) returning) |> Expect.equal (ship wandered)
                        , \_ -> ship (apply (seconds 10) returning) |> Expect.equal (ship wandered)
                        , \_ -> (apply (seconds 10) returning).anchored |> Expect.equal True
                        ]
                        ()
            , test "ReturnToShip again on the way back changes nothing" <|
                \_ ->
                    let
                        midway =
                            apply (seconds 0.3) returning
                    in
                    (apply [ ReturnToShip ] midway).landParty |> Expect.equal midway.landParty
            , test "a wreck during the return puts the party aboard at once" <|
                \_ ->
                    let
                        midway =
                            apply (seconds 0.3) returning

                        hull =
                            midway.hull
                    in
                    (apply [ Tick 20 ] { midway | hull = { hull | health = 0 } }).landParty |> Expect.equal Aboard
            , test "the return walk waits while the graphics are lost and goes on after" <|
                \_ ->
                    let
                        lost =
                            apply [ GraphicsLost ] returning
                    in
                    Expect.all
                        [ \_ -> (apply (seconds 3) lost).landParty |> Expect.equal lost.landParty
                        , \_ -> (apply (GraphicsRestored :: seconds 10) lost).landParty |> Expect.equal Aboard
                        ]
                        ()
            , test "a steering button pressed on the way back is let go on boarding" <|
                \_ ->
                    let
                        boarded =
                            apply (Steer Left True :: Walk True :: seconds 10) returning
                    in
                    ( boarded.landParty == Aboard, boarded.touchLeft, boarded.touchWalk ) |> Expect.equal ( True, False, False )
            ]
        ]
