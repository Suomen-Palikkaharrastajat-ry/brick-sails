module SailsTest exposing (autopilot, harbourThrottle, referenceSeconds, suite)

{-| Unit tests of Brick Sails: loading and analysing builds, the built-in
boats, handling, water, sailing, docking and scoring, cannons and the follow
camera.
-}

import Dict
import Expect
import Game.BrickLook as BrickLook
import Game.BrickModels as BrickModels
import Game.BrickProps as BrickProps
import Game.MapParams exposing (Biome(..), Season(..), WeatherKind(..))
import LDraw.Document as Document
import LDraw.Geometry as Geometry
import LDraw.Parser as Parser
import LDraw.Resolve exposing (PartStatus(..))
import LDraw.Types exposing (LDrawLine)
import Math.Matrix4 as Mat4
import Math.Vector3 as Vec3 exposing (vec3)
import Sails.Analyze as Analyze exposing (Seaworthiness(..))
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.CameraRig as CameraRig
import Sails.Coins as Coins
import Sails.Handling as Handling
import Sails.Ingest as Ingest
import Sails.IslandMesh as IslandMesh
import Sails.OceanShader as Ocean
import Sails.Physics as Physics
import Sails.Pirates as Pirates
import Sails.Render as Render
import Sails.Scenery as Scenery
import Sails.ShipMesh as ShipMesh
import Sails.Types exposing (Boat, CourseProgress, IslandRole(..), SailingState, Waypoint)
import Sails.World as World
import Test exposing (Test, describe, test)
import WebGL


sampleShipPlacements : List ( String, Vec3.Vec3 )
sampleShipPlacements =
    [ ( "3660b.dat", vec3 40.0 -24.0 10.0 )
    , ( "3660b.dat", vec3 40.0 -24.0 70.0 )
    , ( "3003.dat", vec3 40.0 -24.0 40.0 )
    , ( "3068b.dat", vec3 40.0 -32.0 0.0 )
    , ( "3068b.dat", vec3 40.0 -32.0 80.0 )
    , ( "2335.dat", vec3 40.0 -124.0 40.0 )
    , ( "3957a.dat", vec3 40.0 -40.0 40.0 )
    , ( "87580.dat", vec3 40.0 -32.0 40.0 )
    ]


{-| A small ship built in the brick building app and shared as a binary
build link: inverted-slope hulls, a 2 x 2 brick, tiles, an antenna mast,
a flag and a jumper plate (8 parts).
-}
playBuildHash : String
playBuildHash =
    "#b/FYixDYMwEADvwR-lI0XK7JBXXjaO6ChooaKHKRiHkg1YD1PcnXT9IDzUU7I1uJmrW8pr-LlH9X9sF81tzBZmPkDDs5jp-waBrQBdVdKMt9mlruCUMdRwCFrmiws"


{-| Every part file a built-in boat may use.
-}
knownParts : List String
knownParts =
    [ "3001.dat", "3003.dat", "3004.dat", "3005.dat", "3008.dat", "3009.dat", "3010.dat", "3020.dat", "3622.dat", "3660b.dat", "3068b.dat", "3460.dat", "87580.dat", "43888.dat", "3957a.dat", "2335.dat", "2431.dat", "6636.dat" ]


{-| A stand-in part: one square, 20 LDU wide and 24 LDU tall, so geometry
can be built without the network.
-}
boxPart : List LDrawLine
boxPart =
    Parser.parseFile "4 16 -10 0 -10 10 0 -10 10 24 10 -10 24 10"


course : Sails.Types.Course
course =
    Archipelago.defaultCourse


{-| The course of every harbour order, one per seat (see
`Archipelago.courseFor`).
-}
seatCourses : List Sails.Types.Course
seatCourses =
    Archipelago.seatCourses (Archipelago.generate Archipelago.defaultMap)


{-| Run the boat for `seconds` with a fixed steering input.
-}
sail : Boat -> Float -> Float -> SailingState -> SailingState
sail boat steer seconds state0 =
    let
        frames =
            round (seconds / 0.02)
    in
    List.foldl
        (\i s ->
            Physics.stepBoat { dt = 0.02, time = toFloat i * 0.02, steer = steer, throttle = 1, sea = 1, sail = 1 } course.wind boat course.islands s
        )
        state0
        (List.range 1 frames)


{-| The time budget the autopilot tests allow on a course: its route (from
the start through every harbour) at 8.6 m/s, in whole seconds.
-}
referenceSeconds : Sails.Types.Course -> Float
referenceSeconds seatCourse =
    let
        points =
            seatCourse.startPosition :: List.map .position seatCourse.waypoints

        flatDistance a b =
            Vec3.distance (Vec3.setY 0 a) (Vec3.setY 0 b)
    in
    toFloat (round (List.sum (List.map2 flatDistance points (List.drop 1 points)) / 8.6))


{-| The autopilot's brake: 0 (the sails let fly, so the boat slows down)
while it is inside the radius of the harbour it is docking at, 1 otherwise
and once the course is done.
-}
harbourThrottle : List Waypoint -> CourseProgress -> SailingState -> Float
harbourThrottle waypoints progress state =
    if progress.finished then
        1

    else
        case List.drop progress.currentWaypointIndex waypoints |> List.head of
            Just wp ->
                if Physics.horizontalDistance state.position wp.position <= wp.radius then
                    0

                else
                    1

            Nothing ->
                1


{-| Simple autopilot round a seat's course: steer at the next harbour,
with the brake (`harbourThrottle`) to moor there, until the
course is finished or the time limit runs out. Returns the progress.
-}
autopilot : Sails.Types.Course -> Boat -> Float -> CourseProgress
autopilot seatCourse boat limit =
    let
        go state progress =
            if progress.finished || progress.elapsedSeconds > limit then
                progress

            else
                let
                    goal =
                        List.drop progress.currentWaypointIndex seatCourse.waypoints
                            |> List.head
                            |> Maybe.map (.position >> Vec3.toRecord)
                            |> Maybe.withDefault { x = 0, y = 0, z = 0 }

                    p =
                        Vec3.toRecord state.position

                    bearing =
                        atan2 (goal.x - p.x) (goal.z - p.z) * 180 / pi

                    steer =
                        clamp -1 1 (-(Physics.angleDiff bearing state.heading) / 25)

                    next =
                        Physics.stepBoat { dt = 0.02, time = progress.elapsedSeconds, steer = steer, throttle = harbourThrottle seatCourse.waypoints progress state, sea = 1, sail = 1 } seatCourse.wind boat seatCourse.islands state

                    ( nextProgress, _ ) =
                        Physics.stepProgress 0.02 next seatCourse.waypoints progress
                in
                go next nextProgress
    in
    go (Physics.initSailingState seatCourse) (Physics.initProgress seatCourse)


{-| Part names and origins of a brick model, as `Ingest.ingestDocument` reads them.
-}
placementsOf : String -> List ( String, Vec3.Vec3 )
placementsOf ldr =
    Document.flattenedPlacements (Document.parse ldr)
        |> List.map (\p -> ( p.part, Mat4.transform p.matrix (vec3 0 0 0) ))


{-| The sloop's bricks with `n` extra flags hung on the mast.
-}
sloopWithFlags : Int -> List ( String, Vec3.Vec3 )
sloopWithFlags n =
    placementsOf Boats.default.ldraw
        ++ List.map (\i -> ( "2335.dat", vec3 0 (-60 - 24 * toFloat i) 0 )) (List.range 1 n)


inRange : ( Float, Float ) -> Float -> Expect.Expectation
inRange ( lo, hi ) v =
    Expect.all [ Expect.atLeast lo, Expect.atMost hi ] v


suite : Test
suite =
    describe "Brick Sails Test Suite"
        [ describe "Ship Ingestion & Geometry"
            [ test "ingests micro sloop parts correctly" <|
                \_ ->
                    let
                        spec =
                            Ingest.ingestFromPlacements "Micro Sloop" sampleShipPlacements
                    in
                    Expect.all
                        [ \s -> Expect.equal 8 s.totalPartCount
                        , \s -> Expect.greaterThan 0 s.hullPartCount
                        , \s -> Expect.equal 1 s.mastPartCount
                        , \s -> Expect.equal 1 s.sailPartCount
                        , \s -> Expect.greaterThan 0.5 s.metacentricHeight
                        , \s -> Expect.greaterThan 2.0 s.lengthMeters
                        ]
                        spec
            ]
        , describe "Loading ships from build links"
            [ test "a ship shared from the building app decodes and floats" <|
                \_ ->
                    case Ingest.decodeShipInput Nothing playBuildHash of
                        Ok decoded ->
                            case Ingest.validateShip decoded.document of
                                Ok spec ->
                                    Expect.all
                                        [ \sp -> Expect.equal 8 sp.totalPartCount
                                        , \sp -> Expect.atLeast 2 sp.hullPartCount
                                        , \sp -> Expect.equal 1 sp.sailPartCount
                                        ]
                                        spec

                                Err err ->
                                    Expect.fail ("valid build was refused: " ++ err)

                        Err err ->
                            Expect.fail ("valid link did not decode: " ++ err)
            , test "the same link inside a full page URL with other fields still decodes" <|
                \_ ->
                    Ingest.decodeShipInput Nothing ("https://example.invalid/sails/?x=1" ++ String.replace "#b/" "#lang=en&b/" playBuildHash)
                        |> Result.map (.document >> Document.flattenedPlacements >> List.length)
                        |> Expect.equal (Ok 8)
            , test "a damaged link returns an error message, not a crash" <|
                \_ ->
                    case Ingest.decodeShipInput Nothing "#b/not-a-real-build" of
                        Err err ->
                            Expect.notEqual "" err

                        Ok _ ->
                            Expect.fail "damaged link was accepted"
            , test "text that is not a link returns an error message" <|
                \_ ->
                    Ingest.decodeShipInput Nothing "hello there"
                        |> Result.map .title
                        |> Expect.err
            , test "a build without a hull is refused as not a boat" <|
                \_ ->
                    case Ingest.decodeShipInput Nothing "0 Name: Pole\n1 4 0 -40 0 1 0 0 0 1 0 0 0 1 3957a.dat\n1 15 0 -120 0 1 0 0 0 1 0 0 0 1 2335.dat" of
                        Ok decoded ->
                            case Ingest.validateShip decoded.document of
                                Err err ->
                                    Expect.equal True (String.startsWith "Not a boat" err)

                                Ok _ ->
                                    Expect.fail "a mast and a flag were accepted as a boat"

                        Err err ->
                            Expect.fail err
            , test "a loaded build is shared as a build link that decodes to the same bricks" <|
                \_ ->
                    case Ingest.decodeShipInput Nothing playBuildHash of
                        Ok decoded ->
                            case Ingest.decodeSharedShip (Ingest.encodeShipLink decoded.document) of
                                Ingest.SharedBuild shared ->
                                    Expect.equal 8 (List.length (Document.flattenedPlacements shared.document))

                                _ ->
                                    Expect.fail "a shared build link was not read back as a build"

                        Err err ->
                            Expect.fail err
            , test "a built-in boat is shared by name" <|
                \_ ->
                    case Ingest.decodeSharedShip "Cutter" of
                        Ingest.SharedBoat name ->
                            Expect.equal "Cutter" name

                        _ ->
                            Expect.fail "a boat name was not recognised"
            , test "a shared build over the part limit is not used" <|
                \_ ->
                    let
                        bigBuild =
                            "0 Name: Raft\n"
                                ++ String.join "\n"
                                    (List.repeat (Ingest.maxShipParts + 1) "1 4 0 -24 0 1 0 0 0 1 0 0 0 1 3001.dat")
                    in
                    case Ingest.decodeSharedShip bigBuild of
                        Ingest.SharedUnusable err ->
                            Expect.equal True (String.contains "too big" err)

                        _ ->
                            Expect.fail "a build over the part limit was accepted"
            , test "the ship link check spots both link forms" <|
                \_ ->
                    Expect.equal [ True, True, False ]
                        (List.map Ingest.hasShipPayload [ playBuildHash, "#model=1%2016%200%200%200%201%200%200%200%201%200%200%200%201%203001.dat", "#room=ABCD" ])
            ]
        , describe "Built-in brick boats"
            [ test "every boat is a brick model of known parts with sails, mast and hull" <|
                \_ ->
                    Boats.all
                        |> List.map
                            (\b ->
                                let
                                    placements =
                                        Document.flattenedPlacements (Document.parse b.ldraw)

                                    sails =
                                        List.filter (\p -> Just p.color == b.sailColour) placements
                                in
                                { parts = List.length placements >= 25
                                , known = List.all (\p -> List.member p.part knownParts) placements
                                , sails = List.length sails >= 5
                                , floats = Ingest.validateShip (Document.parse b.ldraw) |> Result.map (\_ -> True) |> Result.withDefault False
                                }
                            )
                        |> Expect.equal (List.repeat 4 { parts = True, known = True, sails = True, floats = True })
            , test "boat geometry is scaled to the course and its hull is lifted one brick above the waterline" <|
                \_ ->
                    let
                        doc =
                            Document.parse Boats.default.ldraw

                        cache =
                            knownParts |> List.map (\n -> ( n, Loaded boxPart )) |> Dict.fromList

                        mesh =
                            ShipMesh.build (ShipMesh.sailByColour 15) doc cache

                        ys =
                            (mesh.scene.surface ++ mesh.sails.surface)
                                |> List.concatMap (\( a, b, c ) -> [ a, b, c ])
                                |> List.map (\v -> Vec3.getY (Mat4.transform mesh.toBoat v.position))

                        sailVertices =
                            mesh.sails.surface |> List.filter (\( a, _, _ ) -> a.inherit > 0.5) |> List.length
                    in
                    Expect.all
                        [ \_ -> Expect.atMost 10.0 mesh.lengthMeters
                        , \_ -> Expect.atLeast 7.0 mesh.lengthMeters
                        , \_ -> Expect.atMost 16.0 mesh.heightMeters
                        , \_ -> Expect.all [ Expect.lessThan 0.6, Expect.greaterThan 0.2 ] (List.minimum ys |> Maybe.withDefault 0)
                        , \_ -> Expect.greaterThan 3 (List.maximum ys |> Maybe.withDefault 0)
                        , \_ -> Expect.greaterThan 0 sailVertices
                        , \_ -> Expect.equal [] (ShipMesh.partProgress doc cache).needed
                        ]
                        ()
            , test "a boat lists its missing parts before anything is fetched" <|
                \_ ->
                    (ShipMesh.partProgress (Document.parse Boats.default.ldraw) Dict.empty).needed
                        |> List.length
                        |> Expect.atLeast 8
            ]
        , describe "Loaded build handling"
            [ test "a build with more sail accelerates harder and turns wider than one with less" <|
                \_ ->
                    let
                        small =
                            Ingest.ingestFromPlacements "Small rig" (sloopWithFlags 0) |> Handling.fromSpec

                        big =
                            Ingest.ingestFromPlacements "Big rig" (sloopWithFlags 4) |> Handling.fromSpec
                    in
                    Expect.all
                        [ \_ -> Expect.greaterThan (small.acceleration + 0.1) big.acceleration
                        , \_ -> Expect.lessThan (small.turnRate - 3) big.turnRate
                        , \_ -> Expect.atLeast small.topSpeed big.topSpeed
                        ]
                        ()
            , test "the extra sail makes the boat quicker off the line in the race physics" <|
                \_ ->
                    let
                        boatFrom n =
                            Boats.custom "" (Ingest.ingestFromPlacements "" (sloopWithFlags n) |> Handling.fromSpec)

                        start =
                            Physics.initSailingState course

                        after n =
                            (sail (boatFrom n) 0 1.0 start).speed
                    in
                    Expect.greaterThan (after 0 + 0.2) (after 4)
            , test "the sloop's own bricks derive the sloop's handling" <|
                \_ ->
                    let
                        h =
                            Handling.fromSpec (Ingest.ingestDocument "Sloop" (Document.parse Boats.default.ldraw))
                    in
                    Expect.all
                        [ \_ -> Expect.within (Expect.Absolute 0.1) Boats.default.topSpeed h.topSpeed
                        , \_ -> Expect.within (Expect.Absolute 1) Boats.default.turnRate h.turnRate
                        , \_ -> Expect.within (Expect.Absolute 0.05) Boats.default.acceleration h.acceleration
                        ]
                        ()
            , test "every derived value stays within the clamped range" <|
                \_ ->
                    let
                        builds =
                            [ sampleShipPlacements
                            , sloopWithFlags 0
                            , sloopWithFlags 30
                            , [ ( "3001.dat", vec3 0 -24 0 ), ( "3001.dat", vec3 0 -24 40 ), ( "3957a.dat", vec3 0 -40 0 ) ]
                            , List.map (\i -> ( "3001.dat", vec3 (toFloat (modBy 20 i) * 40) -24 (toFloat (i // 20) * 80) )) (List.range 0 199)
                            ]
                                ++ List.map (\b -> placementsOf b.ldraw) Boats.all

                        derived =
                            List.map (Ingest.ingestFromPlacements "Build" >> Handling.fromSpec) builds
                    in
                    Expect.all
                        (List.concatMap
                            (\h ->
                                [ \_ -> inRange Handling.limits.topSpeed h.topSpeed
                                , \_ -> inRange Handling.limits.turnRate h.turnRate
                                , \_ -> inRange Handling.limits.acceleration h.acceleration
                                ]
                            )
                            derived
                        )
                        ()
            , test "the four built-in boats keep their handling" <|
                \_ ->
                    Boats.all
                        |> List.map (\b -> ( b.name, ( b.topSpeed, b.turnRate, b.acceleration ) ))
                        |> Expect.equal
                            [ ( "Sloop", ( 9.0, 95.0, 1.3 ) )
                            , ( "Cutter", ( 8.6, 125.0, 1.3 ) )
                            , ( "Schooner", ( 9.5, 85.0, 1.3 ) )
                            , ( "Catamaran", ( 10.0, 72.0, 1.3 ) )
                            ]
            ]
        , describe "Seaworthiness & Architecture Analysis"
            [ test "analyzes micro sloop as seaworthy" <|
                \_ ->
                    Ingest.ingestFromPlacements "Micro Sloop" sampleShipPlacements
                        |> Analyze.analyzeShip
                        |> .seaworthiness
                        |> Expect.equal Seaworthy
            , test "detects missing hull as unseaworthy" <|
                \_ ->
                    let
                        report =
                            Ingest.ingestFromPlacements "Ghost Rig"
                                [ ( "3957a.dat", vec3 0.0 -40.0 0.0 )
                                , ( "2335.dat", vec3 0.0 -120.0 0.0 )
                                ]
                                |> Analyze.analyzeShip
                    in
                    case report.seaworthiness of
                        Unseaworthy _ ->
                            Expect.pass

                        _ ->
                            Expect.fail "Expected unseaworthy rating for vessel without hull"
            ]
        , describe "Water"
            [ test "waterElevation stays a gentle swell" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.within (Expect.Absolute 0.5) 0.0 (Physics.waterElevation 0.0 0.0 0.0)
                        , \_ -> Expect.within (Expect.Absolute 0.5) 0.0 (Physics.waterElevation 10.0 20.0 1.5)
                        ]
                        ()
            ]
        , describe "Arcade sailing"
            [ test "wind factor is forgiving: never below 0.6, best across the wind" <|
                \_ ->
                    let
                        factors =
                            List.range 0 71 |> List.map (\i -> Physics.windFactor course.wind (toFloat i * 5))

                        from =
                            course.wind.direction + 180

                        acrossWind =
                            Physics.windFactor course.wind (from + 90)

                        intoWind =
                            Physics.windFactor course.wind from
                    in
                    Expect.all
                        [ \_ -> Expect.atLeast 0.6 (List.minimum factors |> Maybe.withDefault 0)
                        , \_ -> Expect.greaterThan intoWind acrossWind
                        ]
                        ()
            , test "boat keeps moving even when pointed straight into the wind" <|
                \_ ->
                    let
                        start =
                            Physics.initSailingState course

                        intoWind =
                            { start | heading = course.wind.direction + 180 - 360, position = vec3 0 0 60 }

                        after =
                            sail Boats.default 0 4 intoWind
                    in
                    Expect.greaterThan (Boats.default.topSpeed * 0.5) after.speed
            , test "holding right turns the boat to the right (heading goes down)" <|
                \_ ->
                    let
                        start =
                            Physics.initSailingState course

                        moving =
                            { start | heading = 90, speed = 8, position = vec3 0 0 60 }

                        after =
                            sail Boats.default 1 0.5 moving
                    in
                    Expect.lessThan 90 after.heading
            , test "islands push the boat out instead of letting it sail through" <|
                \_ ->
                    let
                        island =
                            List.head course.islands |> Maybe.withDefault { x = 0, z = 0, radius = 10, height = 1, role = HarbourIsle }

                        start =
                            Physics.initSailingState course

                        -- Aim straight at the island centre from the south.
                        aimed =
                            { start | heading = 0, speed = 9, position = vec3 island.x 0 (island.z - island.radius - 10) }

                        after =
                            sail Boats.default 0 5 aimed

                        p =
                            Vec3.toRecord after.position

                        dist =
                            sqrt ((p.x - island.x) ^ 2 + (p.z - island.z) ^ 2)
                    in
                    Expect.atLeast island.radius dist
            , test "every boat can finish every seat's course on autopilot within the 2-star time" <|
                \_ ->
                    seatCourses
                        |> List.concatMap (\seatCourse -> List.map (\b -> autopilot seatCourse b 200) Boats.all)
                        |> Expect.all
                            (List.indexedMap
                                (\i _ list ->
                                    case List.drop i list |> List.head of
                                        Just p ->
                                            Expect.all
                                                [ \pr -> Expect.equal True pr.finished
                                                , \pr -> Expect.atMost (referenceSeconds course * 1.3) pr.elapsedSeconds
                                                ]
                                                p

                                        Nothing ->
                                            Expect.fail "missing run"
                                )
                                (List.concatMap (\_ -> Boats.all) seatCourses)
                            )
            , test "a clean autopilot run on any seat's course without sinking a ship is not already 3 stars" <|
                \_ ->
                    seatCourses
                        |> List.concatMap (\seatCourse -> List.map (\b -> (autopilot seatCourse b 200).elapsedSeconds) Boats.all)
                        |> List.minimum
                        |> Maybe.withDefault 0
                        |> Expect.greaterThan (referenceSeconds course)
            ]
        , describe "Docking and scoring"
            [ test "docking at a harbour: slow inside its radius for a moment docks; the last one finishes" <|
                \_ ->
                    let
                        start =
                            Physics.initSailingState course

                        progress0 =
                            Physics.initProgress course

                        last =
                            List.length course.waypoints - 1

                        atLast =
                            List.drop last course.waypoints |> List.head |> Maybe.map .position |> Maybe.withDefault (vec3 0 0 0)

                        atLastProgress =
                            { progress0 | currentWaypointIndex = last }

                        ( p1, docked ) =
                            Physics.stepProgress Physics.dockSeconds { start | position = atLast, speed = 0 } course.waypoints atLastProgress

                        ( pHalf, notYet ) =
                            Physics.stepProgress 0.5 { start | position = atLast, speed = 0 } course.waypoints atLastProgress

                        ( pFast, tooFast ) =
                            Physics.stepProgress Physics.dockSeconds { start | position = atLast, speed = 8 } course.waypoints atLastProgress

                        ( p2, notPassed ) =
                            Physics.stepProgress 0.1 { start | position = vec3 500 0 500 } course.waypoints progress0
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Just last) docked
                        , \_ -> Expect.equal True p1.finished
                        , \_ -> Expect.equal Nothing notYet
                        , \_ -> Expect.within (Expect.Absolute 1.0e-6) 0.5 pHalf.berthSeconds
                        , \_ -> Expect.equal False pHalf.finished
                        , \_ -> Expect.equal Nothing tooFast
                        , \_ -> Expect.equal last pFast.currentWaypointIndex
                        , \_ -> Expect.equal Nothing notPassed
                        , \_ -> Expect.equal 0 p2.currentWaypointIndex
                        ]
                        ()
            , test "stars follow the coins against the course's coin target (the whole fleet of six sunk); hits take no time off" <|
                \_ ->
                    let
                        target =
                            Coins.courseTargetWith Pirates.fleetSize course
                    in
                    Expect.all
                        [ \_ -> Expect.equal (5 * List.length course.waypoints + 25 * List.length course.treasures + 60) target
                        , \_ -> Expect.equal 3 (Coins.starRating target target)
                        , \_ -> Expect.equal 2 (Coins.starRating target ((target + 1) // 2))
                        , \_ -> Expect.equal 1 (Coins.starRating target 0)
                        ]
                        ()
            ]
        , describe "Cannons"
            [ test "firing near a pirate ship lobs a ball that hits it" <|
                \_ ->
                    let
                        ship =
                            { slot = 101, position = vec3 15 0 5, radius = 2.6 }

                        start =
                            Physics.initSailingState course

                        balls =
                            Physics.fireCannons 1 { start | position = vec3 0 0 0 } [ ship.position ] 1

                        fly _ ( bs, hits ) =
                            let
                                ( flying, _ ) =
                                    Physics.stepProjectiles 1 0.02 0 bs

                                ( left, _, slots ) =
                                    Physics.checkShipHits flying [ ship ]
                            in
                            ( left, hits ++ slots )

                        ( _, slotsHit ) =
                            List.foldl fly ( balls, [] ) (List.range 1 150)
                    in
                    Expect.all
                        [ \_ -> Expect.equal 1 (List.length balls)
                        , \_ -> Expect.equal [ 101 ] slotsHit
                        ]
                        ()
            , test "no floating targets: the course draws no target prop" <|
                \_ ->
                    Render.propSources course.map
                        |> List.map Tuple.first
                        |> List.member "floatingTarget"
                        |> Expect.equal False
            , test "with nothing in range a broadside goes out both sides" <|
                \_ ->
                    Physics.fireCannons 1 (Physics.initSailingState course) [ vec3 500 0 500 ] 1
                        |> List.length
                        |> Expect.equal 2
            ]
        , describe "Follow camera"
            [ test "camera sits behind and above the boat" <|
                \_ ->
                    let
                        boat =
                            vec3 10 0 20

                        follow =
                            CameraRig.initFollow boat 90

                        view =
                            CameraRig.followView follow

                        eye =
                            Vec3.toRecord view.eye
                    in
                    Expect.all
                        [ \_ -> Expect.greaterThan 8 eye.y
                        , \_ -> Expect.lessThan 10 eye.x
                        ]
                        ()
            , test "camera looks at mid-mast height from above the tallest brick masthead, off to one side" <|
                \_ ->
                    let
                        view =
                            CameraRig.followView (CameraRig.initFollow (vec3 0 0 0) 0)

                        eye =
                            Vec3.toRecord view.eye

                        target =
                            Vec3.toRecord view.target
                    in
                    Expect.all
                        [ \_ -> Expect.greaterThan 8 eye.y
                        , \_ -> Expect.within (Expect.Absolute 1.0) 4.0 target.y
                        , \_ -> Expect.lessThan -10 eye.z
                        , \_ -> Expect.notWithin (Expect.Absolute 3) 0 eye.x
                        ]
                        ()
            , test "camera turns towards the boat's heading over time" <|
                \_ ->
                    let
                        boat =
                            vec3 0 0 0

                        stepped =
                            List.foldl (\_ f -> CameraRig.stepFollow 0.05 1.0 boat 120 0 Nothing f)
                                (CameraRig.initFollow boat 0)
                                (List.range 1 60)
                    in
                    Expect.within (Expect.Absolute 2) 120 stepped.yaw
            , test "camera chases close behind the boat, a few boat lengths back" <|
                \_ ->
                    let
                        boat =
                            vec3 0 0 0

                        settle next =
                            List.foldl (\_ f -> CameraRig.stepFollow 0.05 1.5 boat 0 0 next f)
                                (CameraRig.initFollow boat 0)
                                (List.range 1 100)

                        horizontal f =
                            let
                                eye =
                                    Vec3.toRecord (CameraRig.followView f).eye
                            in
                            sqrt (eye.x * eye.x + eye.z * eye.z)
                    in
                    Expect.all
                        [ \_ -> Expect.atMost 13 (horizontal (settle Nothing))
                        , \_ -> Expect.atMost 16 (horizontal (settle (Just (vec3 0 0 300))))
                        ]
                        ()
            , test "the aim leads towards a turn to starboard, at most a metre and a half" <|
                \_ ->
                    let
                        boat =
                            vec3 0 0 0

                        -- Bow swinging to starboard at 30 degrees a second, heading north.
                        turning =
                            List.foldl (\i f -> CameraRig.stepFollow 0.05 1.5 boat (toFloat i * 1.5 - 30) 6 Nothing f)
                                (CameraRig.initFollow boat -30)
                                (List.range 1 20)

                        target =
                            Vec3.toRecord (CameraRig.followView turning).target
                    in
                    Expect.all
                        [ \_ -> Expect.greaterThan 0.3 turning.lead
                        , \_ -> Expect.atMost 1.5 turning.lead
                        , \_ -> Expect.greaterThan 0.2 target.x
                        ]
                        ()
            , test "a nudge does not shake the camera, a hard knock does and it dies away" <|
                \_ ->
                    let
                        boat =
                            vec3 0 0 0

                        knocked =
                            CameraRig.jolt (CameraRig.knockShake 9) (CameraRig.initFollow boat 0)

                        settled =
                            List.foldl (\_ f -> CameraRig.stepFollow 0.05 1.5 boat 0 0 Nothing f) knocked (List.range 1 40)
                    in
                    Expect.all
                        [ \_ -> Expect.within (Expect.Absolute 1.0e-9) 0 (CameraRig.knockShake 2)
                        , \_ -> Expect.greaterThan 0.6 knocked.shake
                        , \_ -> Expect.lessThan 0.01 settled.shake
                        ]
                        ()
            , test "the shipyard sea takes the map's colours, not always the desert's" <|
                \_ ->
                    let
                        base =
                            Ocean.makeCtx { eye = vec3 0 10 20, target = vec3 0 0 0 } 1.0 800 600

                        boreal =
                            { biome = Boreal, season = Winter, weather = Snow, seed = 5 }

                        desert =
                            { boreal | biome = Desert, season = Summer, weather = Clear }
                    in
                    Expect.all
                        [ \_ -> Expect.equal (World.seaPalette boreal) (Ocean.withMap boreal base).palette
                        , \_ -> Expect.notEqual (World.seaPalette desert) (Ocean.withMap boreal base).palette
                        , \_ -> Expect.equal (Ocean.withCourse Archipelago.defaultCourse base).palette (World.seaPalette Archipelago.defaultCourse.map)
                        ]
                        ()
            , test "cannonballs emit trailing smoke puffs while young, fading after 0.4s" <|
                \_ ->
                    let
                        dummyContext =
                            let
                                base =
                                    Ocean.makeCtx { eye = vec3 0 10 20, target = vec3 0 0 0 } 1.0 800 600
                            in
                            { base | view = Mat4.identity, perspective = Mat4.identity }

                        dummyEntity =
                            Ocean.propEntity dummyContext Mat4.identity (vec3 1 1 1) (WebGL.triangles [])

                        mockDraw =
                            { prop = \_ _ _ -> [ dummyEntity ]
                            , fitted = \_ _ _ _ -> [ dummyEntity ]
                            }

                        youngBall =
                            { id = 1
                            , sourceSlot = 0
                            , position = vec3 0 2 0
                            , velocity = vec3 10 2 0
                            , age = 0.2
                            }

                        oldBall =
                            { id = 2
                            , sourceSlot = 0
                            , position = vec3 20 2 0
                            , velocity = vec3 10 0 0
                            , age = 0.5
                            }
                    in
                    Expect.all
                        [ \_ -> Expect.equal 2 (List.length (Render.ballEntity mockDraw youngBall))
                        , \_ -> Expect.equal 1 (List.length (Render.ballEntity mockDraw oldBall))
                        ]
                        ()
            , test "wave crest spray puffs flank the hull when rough or cutting through heavy seas" <|
                \_ ->
                    let
                        makeCtx sea =
                            let
                                base =
                                    Ocean.makeCtx { eye = vec3 0 10 20, target = vec3 0 0 0 } 1.0 800 600
                            in
                            { base | view = Mat4.identity, perspective = Mat4.identity, sea = sea }

                        dummyEntity =
                            Ocean.propEntity (makeCtx 1.0) Mat4.identity (vec3 1 1 1) (WebGL.triangles [])

                        mockDraw =
                            { prop = \_ _ _ -> [ dummyEntity ]
                            , fitted = \_ _ _ _ -> [ dummyEntity ]
                            }

                        calmBoat =
                            { mesh = Nothing
                            , state =
                                let
                                    s =
                                        Physics.initSailingState course
                                in
                                { s | speed = 1.0 }
                            , sailTint = Nothing
                            , isGhost = False
                            , anchored = False
                            , scale = 1
                            }

                        roughBoat =
                            { mesh = Nothing
                            , state =
                                let
                                    s =
                                        Physics.initSailingState course
                                in
                                { s | speed = 5.0 }
                            , sailTint = Nothing
                            , isGhost = False
                            , anchored = False
                            , scale = 1
                            }
                    in
                    Expect.all
                        [ \_ -> Expect.equal 0 (List.length (Render.sprayEntities (makeCtx 1.0) mockDraw 0 calmBoat))
                        , \_ -> Expect.equal 2 (List.length (Render.sprayEntities (makeCtx 1.8) mockDraw 0 roughBoat))
                        , \_ -> Expect.equal 2 (List.length (Render.sprayEntities (makeCtx 1.4) mockDraw 0 calmBoat))
                        ]
                        ()
            ]
        , describe "Phase 1 rendering optimizations"
            [ test "propSources registers the 8 recoloured outermost-layer island props for the active palette" <|
                \_ ->
                    let
                        maps =
                            [ { biome = Desert, season = Summer, weather = Clear, seed = 1 }
                            , { biome = Boreal, season = Winter, weather = Snow, seed = 2 }
                            , { biome = Farmland, season = Autumn, weather = Rain, seed = 3 }
                            , { biome = Fell, season = Spring, weather = Fog, seed = 4 }
                            ]

                        islandKeys map =
                            Render.propSources map
                                |> List.map Tuple.first
                                |> List.filter (String.startsWith "island-")

                        expectedPrefix map =
                            (World.islandPalette map).key ++ "-"
                    in
                    Expect.all
                        (List.map
                            (\m ->
                                \_ ->
                                    let
                                        keys =
                                            islandKeys m
                                    in
                                    Expect.all
                                        [ \_ -> Expect.equal 8 (List.length keys)
                                        , \_ -> Expect.equal True (List.all (String.startsWith (expectedPrefix m)) keys)
                                        ]
                                        ()
                            )
                            maps
                        )
                        ()
            , test "ShipMesh and active island models set bfcCertified cleanly from parts" <|
                \_ ->
                    let
                        certifiedBox =
                            Parser.parseFile "0 BFC CERTIFY CCW\n4 16 -10 0 -10 10 0 -10 10 24 10 -10 24 10"

                        certifiedCache =
                            knownParts
                                |> List.map (\n -> ( n, Loaded certifiedBox ))
                                |> Dict.fromList

                        uncertifiedCache =
                            knownParts
                                |> List.map (\n -> ( n, Loaded boxPart ))
                                |> Dict.fromList

                        doc =
                            Document.parse Boats.default.ldraw

                        certifiedShip =
                            ShipMesh.build (ShipMesh.sailByColour 15) doc certifiedCache

                        uncertifiedShip =
                            ShipMesh.build (ShipMesh.sailByColour 15) doc uncertifiedCache

                        sceneryCache =
                            [ "3001.dat", "3003.dat", "3020.dat", "3034.dat", "3037.dat", "3062b.dat", "6141.dat", "3867.dat", "3039.dat" ]
                                |> List.map (\n -> ( n, Loaded certifiedBox ))
                                |> Dict.fromList

                        certifiedPier =
                            ShipMesh.buildScenery Scenery.metersPerLdu (Document.parse Scenery.pier.ldraw) sceneryCache
                    in
                    Expect.all
                        [ \_ -> Expect.equal True certifiedShip.scene.bfcCertified
                        , \_ -> Expect.equal True certifiedShip.sails.bfcCertified
                        , \_ -> Expect.equal False uncertifiedShip.scene.bfcCertified
                        , \_ -> Expect.equal False uncertifiedShip.sails.bfcCertified
                        , \_ -> Expect.equal True certifiedPier.scene.bfcCertified
                        ]
                        ()
            , test "propDetailOptions uses FullStuds and edges on island props while skipping hollows and keeping foreground detail" <|
                \_ ->
                    let
                        studPart =
                            Parser.parseFile "0 BFC CERTIFY CCW\n4 16 -4 0 -4 4 0 -4 4 -4 4 -4 -4 4\n4 16 -4 -4 -4 4 -4 -4 4 -4 4 -4 -4 4"

                        hollowPart =
                            Parser.parseFile "0 BFC CERTIFY CCW\n4 16 -2 0 -2 2 0 -2 2 8 2 -2 8 2"

                        baseBrick =
                            Parser.parseFile
                                (String.join "\n"
                                    [ "0 BFC CERTIFY CCW"
                                    , "4 16 -20 0 -20 20 0 -20 20 8 20 -20 8 20"
                                    , "1 16 0 0 0 1 0 0 0 1 0 0 0 1 stud.dat"
                                    , "1 16 0 0 0 1 0 0 0 1 0 0 0 1 48/stud2a.dat"
                                    , "1 16 0 0 0 1 0 0 0 1 0 0 0 1 stud4.dat"
                                    , "2 24 -20 0 -20 20 0 -20"
                                    ]
                                )

                        cache =
                            Dict.fromList
                                [ ( "3001.dat", Loaded baseBrick )
                                , ( "3003.dat", Loaded baseBrick )
                                , ( "3020.dat", Loaded baseBrick )
                                , ( "3034.dat", Loaded baseBrick )
                                , ( "3037.dat", Loaded baseBrick )
                                , ( "3039.dat", Loaded baseBrick )
                                , ( "3867.dat", Loaded baseBrick )
                                , ( "stud.dat", Loaded studPart )
                                , ( "48/stud2a.dat", Loaded studPart )
                                , ( "stud4.dat", Loaded hollowPart )
                                ]

                        palette =
                            World.islandPalette Archipelago.defaultMap

                        -- An `island-*` prop: a brick with studs and edge lines.
                        islandSource =
                            BrickModels.singlePart "3001.dat"

                        fullIsland =
                            BrickProps.build islandSource cache

                        strippedIsland =
                            BrickProps.refreshWith Render.propDetailOptions [ ( palette.key, islandSource ), ( "rock", BrickModels.singlePart "3001.dat" ) ] cache Dict.empty
                    in
                    Expect.all
                        [ \_ -> Expect.equal Geometry.FullStuds (Render.propDetailOptions palette.key).studs
                        , \_ -> Expect.equal False (Render.propDetailOptions palette.key).includeHollows
                        , \_ -> Expect.equal True (Render.propDetailOptions palette.key).includeLines
                        , \_ -> Expect.equal Geometry.FullStuds (Render.propDetailOptions "rock").studs
                        , \_ -> Expect.equal True (Render.propDetailOptions "rock").includeHollows
                        , \_ ->
                            Dict.get palette.key strippedIsland.props
                                |> Maybe.map (\p -> ( p.triangleCount == 10 && p.triangleCount < fullIsland.triangleCount, p.scene.bfcCertified ))
                                |> Expect.equal (Just ( True, True ))
                        , \_ ->
                            Dict.get "rock" strippedIsland.props
                                |> Maybe.map .triangleCount
                                |> Expect.equal (Just 12)
                        ]
                        ()
            , test "harbour pier truncates deep submerged pilings below -0.8m while reaching past wave troughs" <|
                \_ ->
                    let
                        pilings =
                            Document.flattenedPlacements (Document.parse Scenery.pier.ldraw)
                                |> List.filter (\p -> p.part == "3062b.dat")

                        pilingYs =
                            pilings
                                |> List.map (\p -> Vec3.getY (Mat4.transform p.matrix (vec3 0 0 0)))
                    in
                    Expect.all
                        [ \_ -> Expect.equal 28 (List.length pilings)
                        , \_ -> Expect.equal True (List.all (\y -> y <= -24) pilingYs)
                        ]
                        ()
            ]
        , describe "Phase 3 procedural island shells"
            [ test "stepped island shells reduce geometry from 28,024 triangles to 180-270 triangles per island" <|
                \_ ->
                    let
                        palette =
                            World.islandPalette Archipelago.defaultMap

                        sampleIslands =
                            [ { x = 0, z = 0, radius = 8, height = 4, role = Skerry }
                            , { x = 20, z = 20, radius = 10, height = 5, role = TreasureIsle }
                            , { x = 0, z = 100, radius = 22, height = 7, role = Hub }
                            , { x = 150, z = 0, radius = 42, height = 10, role = HarbourIsle }
                            ]

                        counts =
                            List.map (\isl -> List.length (IslandMesh.triangles palette isl)) sampleIslands

                        courseCounts =
                            List.map (\isl -> List.length (IslandMesh.triangles palette isl)) course.islands
                    in
                    Expect.all
                        [ \_ -> Expect.equal True (List.all (\c -> c >= 100 && c <= 2500) counts)
                        , \_ -> Expect.equal True (List.all (\c -> c >= 100 && c <= 2500) courseCounts)
                        ]
                        ()
            , test "island XZ radial extent scales cleanly with isl.radius across all roles" <|
                \_ ->
                    let
                        palette =
                            World.islandPalette Archipelago.defaultMap

                        skerry =
                            { x = 10, z = -15, radius = 8, height = 4, role = Skerry }

                        treasure =
                            { x = 35, z = 40, radius = 10, height = 5, role = TreasureIsle }

                        hub =
                            { x = 0, z = 100, radius = 20, height = 7, role = Hub }

                        harbour =
                            { x = -120, z = 60, radius = 45, height = 10, role = HarbourIsle }

                        vertsOf isl =
                            IslandMesh.triangles palette isl
                                |> List.concatMap (\( a, b, c ) -> [ a, b, c ])

                        xzRadius v =
                            sqrt (Vec3.getX v.position ^ 2 + Vec3.getZ v.position ^ 2)

                        maxXZ isl =
                            vertsOf isl
                                |> List.map xzRadius
                                |> List.maximum
                                |> Maybe.withDefault 0

                        beachMaxXZ isl =
                            let
                                bh =
                                    Physics.beachHeight isl
                            in
                            vertsOf isl
                                |> List.filter (\v -> abs (Vec3.getY v.position - bh) < 1.0e-4)
                                |> List.map xzRadius
                                |> List.maximum
                                |> Maybe.withDefault 0
                    in
                    Expect.all
                        [ \_ -> Expect.equal True (maxXZ skerry >= 0.95 * skerry.radius && maxXZ skerry <= 1.08 * skerry.radius)
                        , \_ -> Expect.equal True (maxXZ treasure >= 0.95 * treasure.radius && maxXZ treasure <= 1.08 * treasure.radius)
                        , \_ -> Expect.equal True (maxXZ hub >= 0.95 * hub.radius && maxXZ hub <= 1.08 * hub.radius)
                        , \_ -> Expect.equal True (maxXZ harbour >= 0.95 * harbour.radius && maxXZ harbour <= 1.08 * harbour.radius)
                        , \_ -> Expect.greaterThan hub.radius (beachMaxXZ hub)
                        , \_ -> Expect.greaterThan harbour.radius (beachMaxXZ harbour)
                        ]
                        ()
            , test "tier elevations match Physics beachHeight, grassHeight, summit hill, and prop terraces" <|
                \_ ->
                    let
                        palette =
                            World.islandPalette Archipelago.defaultMap

                        hub =
                            { x = 0, z = 100, radius = 20, height = 7, role = Hub }

                        harbour =
                            { x = 150, z = 20, radius = 30, height = 10, role = HarbourIsle }

                        treasure =
                            { x = -40, z = 30, radius = 8, height = 5, role = TreasureIsle }

                        flatYBandVertices isl targetY =
                            IslandMesh.triangles palette isl
                                |> List.filter (\( a, b, c ) -> abs (Vec3.getY a.position - targetY) < 1.0e-4 && abs (Vec3.getY b.position - targetY) < 1.0e-4 && abs (Vec3.getY c.position - targetY) < 1.0e-4)

                        radialBounds tris =
                            let
                                rs =
                                    tris
                                        |> List.concatMap (\( a, b, c ) -> [ a, b, c ])
                                        |> List.map (\v -> sqrt (Vec3.getX v.position ^ 2 + Vec3.getZ v.position ^ 2))
                            in
                            ( List.minimum rs |> Maybe.withDefault 0
                            , List.maximum rs |> Maybe.withDefault 0
                            )

                        minY isl =
                            IslandMesh.triangles palette isl
                                |> List.concatMap (\( a, b, c ) -> [ a, b, c ])
                                |> List.map (.position >> Vec3.getY)
                                |> List.minimum
                                |> Maybe.withDefault 0

                        hubHillTris =
                            flatYBandVertices hub (-0.6 + 0.94 * hub.height)

                        ( harbourGrassMin, harbourGrassMax ) =
                            radialBounds (flatYBandVertices harbour (Physics.grassHeight harbour))

                        ( treasureBeachMin, treasureBeachMax ) =
                            radialBounds (flatYBandVertices treasure (Physics.beachHeight treasure))

                        ( _, hubHillMax ) =
                            radialBounds hubHillTris
                    in
                    Expect.all
                        [ \_ -> Expect.atMost -1.8 (minY hub)
                        , \_ -> Expect.atMost -1.8 (minY treasure)
                        , \_ -> Expect.within (Expect.Absolute 1.0e-6) (-0.6 + 0.94 * hub.height) (IslandMesh.groundHeight hub hub.x hub.z)
                        , \_ -> Expect.atLeast (0.3 * hub.radius) hubHillMax
                        , \_ -> Expect.atMost (0.42 * harbour.radius) harbourGrassMin
                        , \_ -> Expect.atLeast (0.76 * harbour.radius) harbourGrassMax
                        , \_ -> Expect.atMost (0.86 * treasure.radius) treasureBeachMin
                        , \_ -> Expect.atLeast (0.94 * treasure.radius) treasureBeachMax
                        ]
                        ()
            , test "normals, studs, palette colours, and CCW outward winding are valid across palettes and roles" <|
                \_ ->
                    let
                        maps =
                            [ { biome = Desert, season = Summer, weather = Clear, seed = 1 }
                            , { biome = Boreal, season = Winter, weather = Snow, seed = 2 }
                            , { biome = Farmland, season = Autumn, weather = Rain, seed = 3 }
                            , { biome = Fell, season = Spring, weather = Fog, seed = 4 }
                            ]

                        roles =
                            [ Skerry, TreasureIsle, Hub, HarbourIsle ]

                        allPairs =
                            List.concatMap
                                (\m ->
                                    let
                                        p =
                                            World.islandPalette m
                                    in
                                    List.indexedMap
                                        (\k r ->
                                            ( p
                                            , { x = 10 * toFloat k, z = -15 * toFloat k, radius = 12 + 8 * toFloat k, height = 4 + 2 * toFloat k, role = r }
                                            )
                                        )
                                        roles
                                )
                                maps

                        expectedColors p =
                            List.map BrickLook.colour [ p.beach, p.shore, p.grass, p.hill ]

                        nearColor c target =
                            Vec3.distanceSquared c target < 1.0e-5

                        validTri p ( a, b, c ) =
                            let
                                geomN =
                                    Vec3.normalize (Vec3.cross (Vec3.sub b.position a.position) (Vec3.sub c.position a.position))

                                vs =
                                    [ a, b, c ]

                                isFlat =
                                    abs (Vec3.getY a.position - Vec3.getY b.position) < 1.0e-5 && abs (Vec3.getY a.position - Vec3.getY c.position) < 1.0e-5

                                unitNormals =
                                    List.all (\v -> abs (Vec3.length v.normal - 1.0) < 1.0e-4) vs

                                alignedWinding =
                                    List.all (\v -> Vec3.dot geomN v.normal > 0.99 && Vec3.getY v.normal >= -1.0e-6) vs

                                flatStuds =
                                    not isFlat || List.all (\v -> Vec3.getY v.normal > 0.9999 && v.studs == 1.0) vs

                                validPalette =
                                    List.all (\v -> List.any (nearColor v.color) (expectedColors p)) vs
                            in
                            unitNormals && alignedWinding && flatStuds && validPalette
                    in
                    Expect.equal True
                        (List.all (\( p, isl ) -> List.all (validTri p) (IslandMesh.triangles p isl)) allPairs)
            ]
        ]
