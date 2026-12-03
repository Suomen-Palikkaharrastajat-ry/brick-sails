module GameplayTest exposing (suite)

{-| Tests of the sea, the sails, the weather and the islands.
-}

import Dict
import Expect
import I18n
import LDraw.Document as Document
import LDraw.Parser as Parser
import LDraw.Resolve exposing (PartStatus(..))
import Math.Matrix4 as Mat4
import Math.Vector3 as Vec3
import Pages.Sail as Sail
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.Coins as Coins
import Sails.OceanShader as Ocean
import Sails.Physics as Physics
import Sails.Render as Render
import Sails.Scenery as Scenery
import Sails.ShipMesh as ShipMesh
import Sails.Types exposing (CourseProgress, Faction(..), SailingState, Wind)
import Sails.Weather as Weather exposing (Spell(..), Weather)
import SailsTest
import Test exposing (Test, describe, test)
import WebGL


{-| A fully developed spell of the storm profile that lasts a long time.
-}
developed : Spell -> Weather
developed spell =
    let
        w =
            Weather.init Weather.stormProfile 1

        on s =
            if s == spell then
                1

            else
                0
    in
    { w | spell = spell, left = 1.0e9, squall = on Squall, thunder = on Thunderstorm, lull = on Lull }


course : Sails.Types.Course
course =
    Archipelago.defaultCourse


{-| The course of every harbour order, one per seat (see
`Archipelago.courseFor`).
-}
seatCourses : List Sails.Types.Course
seatCourses =
    Archipelago.seatCourses (Archipelago.generate Archipelago.defaultMap)


{-| A check that must hold for the course of every harbour order.
-}
everySeat : (Sails.Types.Course -> Expect.Expectation) -> Expect.Expectation
everySeat check =
    Expect.all (List.map (\seatCourse -> \_ -> check seatCourse) seatCourses) ()


{-| The highest swell seen over a grid of points and a minute and a half.
-}
peakWave : Float -> Float
peakWave sea =
    List.range 0 90
        |> List.concatMap
            (\i ->
                List.range 0 8
                    |> List.map (\j -> abs (Physics.seaElevation sea (toFloat j * 17) (toFloat j * 11) (toFloat i)))
            )
        |> List.maximum
        |> Maybe.withDefault 0


{-| Sail straight on a heading (the helm holds it) for `seconds`.
-}
holdCourse : Float -> Float -> Float -> SailingState
holdCourse sea heading seconds =
    sailWith { sea = sea, sail = 1, wind = tunedWind, steer = Nothing } heading seconds


{-| Sail from the start on a heading for `seconds` with a sail area, sea
and wind; `steer` holds the helm over instead of keeping the heading.
-}
sailWith : { sea : Float, sail : Float, wind : Wind, steer : Maybe Float } -> Float -> Float -> SailingState
sailWith cfg heading seconds =
    let
        start =
            Physics.initSailingState course
    in
    List.foldl
        (\i s ->
            Physics.stepBoat
                { dt = 0.02
                , time = toFloat i * 0.02
                , steer = Maybe.withDefault (clamp -1 1 (-(Physics.angleDiff heading s.heading) / 10)) cfg.steer
                , throttle = 1
                , sea = cfg.sea
                , sail = cfg.sail
                }
                cfg.wind
                Boats.default
                []
                s
        )
        { start | heading = heading, sail = cfg.sail }
        (List.range 1 (round (seconds / 0.02)))


{-| The wind the boats are tuned for (`Physics.sailLoad` is 1 for full
sail in it), blowing the way the old fixed course's wind did. The sailing
tests use it rather than a generated map's wind, which varies by biome,
season and weather.
-}
tunedWind : Wind
tunedWind =
    { speed = 7.0, direction = 270 }


{-| A storm wind: twice the tuned wind.
-}
gale : Wind
gale =
    { speed = 14, direction = tunedWind.direction }


{-| Heading across the tuned wind (the fastest point of sail).
-}
reach : Float
reach =
    tunedWind.direction + 180 + 90


speedWith : Float -> Wind -> Float
speedWith area wind =
    (sailWith { sea = 1, sail = area, wind = wind, steer = Nothing } reach 10).speed


{-| Degrees turned in two seconds hard over.
-}
turnedWith : Float -> Wind -> Float
turnedWith area wind =
    let
        moving =
            sailWith { sea = 1, sail = area, wind = wind, steer = Nothing } reach 8

        after =
            List.foldl
                (\i s -> Physics.stepBoat { dt = 0.02, time = 8 + toFloat i * 0.02, steer = 1, throttle = 1, sea = 1, sail = area } wind Boats.default [] s)
                moving
                (List.range 1 100)
    in
    abs (Physics.angleDiff after.heading moving.heading)


{-| Autopilot round a seat's course in a weather that keeps going, with a
sail area. Returns the progress when the course is done or `limit` runs out.
-}
raceIn : Sails.Types.Course -> Weather -> Float -> Float -> CourseProgress
raceIn seatCourse weather0 area limit =
    let
        go weather state progress =
            if List.length progress.harboursVisited >= List.length seatCourse.waypoints || progress.elapsedSeconds > limit then
                progress

            else
                let
                    goal =
                        List.filter (\wp -> not (List.member wp.index progress.harboursVisited)) seatCourse.waypoints
                            |> List.head
                            |> Maybe.map (.position >> Vec3.toRecord)
                            |> Maybe.withDefault { x = 0, y = 0, z = 0 }

                    p =
                        Vec3.toRecord state.position

                    bearing =
                        atan2 (goal.x - p.x) (goal.z - p.z) * 180 / pi

                    ( nextWeather, _ ) =
                        Weather.step 0.02 weather

                    now =
                        Weather.conditions seatCourse.wind nextWeather

                    next =
                        Physics.stepBoat
                            { dt = 0.02
                            , time = progress.elapsedSeconds
                            , steer = clamp -1 1 (-(Physics.angleDiff bearing state.heading) / 25)
                            , throttle = SailsTest.harbourThrottle seatCourse.waypoints progress state
                            , sea = now.sea
                            , sail = area
                            }
                            now.wind
                            Boats.default
                            seatCourse.islands
                            state

                    ( nextProgress, _ ) =
                        Physics.stepProgress 0.02 next seatCourse.waypoints progress
                in
                go nextWeather next nextProgress
    in
    go weather0 (Physics.initSailingState seatCourse) (Physics.initProgress seatCourse)


{-| The spells a seed's weather goes through in `seconds`, with how long
each lasted.
-}
spells : Int -> Float -> List ( Spell, Float )
spells seed seconds =
    List.foldl
        (\_ ( w, acc ) ->
            let
                ( next, _ ) =
                    Weather.step 0.1 w
            in
            case acc of
                ( spell, length ) :: rest ->
                    if next.spell == spell then
                        ( next, ( spell, length + 0.1 ) :: rest )

                    else
                        ( next, ( next.spell, 0.1 ) :: ( spell, length ) :: rest )

                [] ->
                    ( next, [ ( next.spell, 0.1 ) ] )
        )
        ( Weather.init Weather.stormProfile seed, [] )
        (List.range 1 (round (seconds / 0.1)))
        |> Tuple.second
        |> List.reverse


{-| Shortest distance from a point to the segment a-b, on the water.
-}
segmentDistance : ( Float, Float ) -> ( Float, Float ) -> ( Float, Float ) -> Float
segmentDistance ( px, pz ) ( ax, az ) ( bx, bz ) =
    let
        dx =
            bx - ax

        dz =
            bz - az

        t =
            clamp 0 1 (((px - ax) * dx + (pz - az) * dz) / max 1.0e-6 (dx * dx + dz * dz))
    in
    sqrt ((px - (ax + t * dx)) ^ 2 + (pz - (az + t * dz)) ^ 2)


{-| A seat's route as legs, from the start line through every harbour.
-}
legs : Sails.Types.Course -> List ( ( Float, Float ), ( Float, Float ) )
legs seatCourse =
    let
        pts =
            (seatCourse.startPosition :: List.map .position seatCourse.waypoints)
                |> List.map (\v -> ( Vec3.getX v, Vec3.getZ v ))
    in
    List.map2 Tuple.pair pts (List.drop 1 pts)


{-| Autopilot that detours to each treasure chest on the leg that passes
nearest it, and then finishes.
-}
treasureHunt : Sails.Types.Course -> Float -> ( CourseProgress, List Int )
treasureHunt seatCourse limit =
    let
        -- The harbour whose leg passes nearest a chest: the hunt turns
        -- off for the chest on the way there.
        detourLeg t =
            let
                route =
                    List.map (.position >> Vec3.toRecord) seatCourse.waypoints

                froms =
                    Vec3.toRecord seatCourse.startPosition :: route

                c =
                    Vec3.toRecord t.position

                offLeg a b =
                    let
                        ex =
                            b.x - a.x

                        ez =
                            b.z - a.z

                        u =
                            clamp 0 1 (((c.x - a.x) * ex + (c.z - a.z) * ez) / max 1.0e-6 (ex * ex + ez * ez))
                    in
                    sqrt ((a.x + ex * u - c.x) ^ 2 + (a.z + ez * u - c.z) ^ 2)
            in
            List.map2 offLeg froms route
                |> List.indexedMap Tuple.pair
                |> List.sortBy Tuple.second
                |> List.head
                |> Maybe.map Tuple.first
                |> Maybe.withDefault 0

        detours =
            List.map (\t -> ( detourLeg t, t )) seatCourse.treasures

        go state progress found =
            if List.length progress.harboursVisited >= List.length seatCourse.waypoints || progress.elapsedSeconds > limit then
                ( progress, found )

            else
                let
                    chest =
                        detours
                            |> List.filter (\( leg, t ) -> leg == List.length progress.harboursVisited && not (List.member t.id found))
                            |> List.head

                    goal =
                        case chest of
                            Just ( _, t ) ->
                                Vec3.toRecord t.position

                            Nothing ->
                                buoyGoal

                    buoyGoal =
                        List.filter (\wp -> not (List.member wp.index progress.harboursVisited)) seatCourse.waypoints
                            |> List.head
                            |> Maybe.map (.position >> Vec3.toRecord)
                            |> Maybe.withDefault { x = 0, y = 0, z = 0 }

                    p =
                        Vec3.toRecord state.position

                    bearing =
                        atan2 (goal.x - p.x) (goal.z - p.z) * 180 / pi

                    next =
                        Physics.stepBoat
                            { dt = 0.02, time = progress.elapsedSeconds, steer = clamp -1 1 (-(Physics.angleDiff bearing state.heading) / 25), throttle = SailsTest.harbourThrottle seatCourse.waypoints progress state, sea = 1, sail = 1 }
                            seatCourse.wind
                            Boats.default
                            seatCourse.islands
                            state

                    ( nextProgress, _ ) =
                        Physics.stepProgress 0.02 next seatCourse.waypoints progress
                in
                go next nextProgress (found ++ List.map .id (Physics.reachedTreasure next seatCourse.treasures found))
    in
    go (Physics.initSailingState seatCourse) (Physics.initProgress seatCourse) []


suite : Test
suite =
    describe "Gameplay"
        [ describe "Sea"
            [ test "normal weather keeps the original swell between wave sets" <|
                \_ ->
                    let
                        original px pz pt =
                            0.22 * sin (2 * pi / 36 * (pz * 0.9 + px * 0.4) - 2 * pi / 36 * 3 * pt) + 0.1 * sin (2 * pi / 22 * (px * 0.8 - pz * 0.5) - 2 * pi / 22 * 2.4 * pt)

                        -- Out of a set: the set envelope is 1 there.
                        x =
                            0

                        z =
                            -50

                        t =
                            0
                    in
                    Expect.within (Expect.Absolute 0.001) (original x z t) (Physics.waterElevation x z t)
            , test "wave sets roll through: some waves are higher than the plain swell" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.greaterThan 0.34 (peakWave 1)
                        , \_ -> Expect.atMost 0.5 (peakWave 1)
                        ]
                        ()
            , test "a storm sea is much bigger, a calm one smaller" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.greaterThan (2 * peakWave 1) (peakWave 2.4)
                        , \_ -> Expect.lessThan (peakWave 1) (peakWave 0.6)
                        ]
                        ()
            , test "big head seas slow the boat; normal seas barely do" <|
                \_ ->
                    let
                        into =
                            Physics.swellHeading + 180

                        calm =
                            (holdCourse 1 into 12).speed

                        rough =
                            (holdCourse 2.4 into 12).speed
                    in
                    Expect.all
                        [ \_ -> Expect.lessThan (calm * 0.92) rough
                        , \_ -> Expect.greaterThan (calm * 0.6) rough
                        ]
                        ()
            , test "the hull pitches and rolls more in a storm sea" <|
                \_ ->
                    let
                        motion sea =
                            List.range 1 40
                                |> List.map (\i -> holdCourse sea 90 (toFloat i * 0.25))
                                |> List.map (\s -> abs s.heel + abs s.pitch)
                                |> List.maximum
                                |> Maybe.withDefault 0
                    in
                    Expect.greaterThan (motion 1 * 1.5) (motion 2.4)
            , test "the boat rides the water" <|
                \_ ->
                    let
                        s =
                            holdCourse 2.4 90 7

                        p =
                            Vec3.toRecord s.position
                    in
                    Expect.within (Expect.Absolute 0.001) (Physics.seaElevation 2.4 p.x p.z 7) p.y
            ]
        , describe "Sails"
            [ test "full sail in the course wind is the tuned sailing" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.within (Expect.Absolute 1.0e-9) 1 (Physics.sailDrive 1 tunedWind)
                        , \_ -> Expect.within (Expect.Absolute 1.0e-9) 0 (Physics.overpower 1 tunedWind)
                        , \_ -> Expect.equal ( "Full", 1.0 ) (Physics.sailLevel Physics.defaultSailLevel)
                        ]
                        ()
            , test "raising the sail is faster, lowering it slower" <|
                \_ ->
                    let
                        speeds =
                            List.map (\( _, area ) -> speedWith area tunedWind) Physics.sailLevels
                    in
                    Expect.all
                        [ \_ -> Expect.equal (List.sort speeds) speeds
                        , \_ -> Expect.greaterThan (speedWith 1 tunedWind * 1.05) (speedWith 1.2 tunedWind)
                        , \_ -> Expect.lessThan (speedWith 1 tunedWind * 0.85) (speedWith 0.65 tunedWind)
                        , \_ -> Expect.greaterThan 0.5 (speedWith 0 tunedWind)
                        ]
                        ()
            , test "less sail steers more easily, extra sail turns wider" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.greaterThan (turnedWith 1 tunedWind) (turnedWith 0.35 tunedWind)
                        , \_ -> Expect.lessThan (turnedWith 1 tunedWind) (turnedWith 1.2 tunedWind)
                        ]
                        ()
            , test "in a gale full sail is overpowered: it heels hard and reefing is faster" <|
                \_ ->
                    let
                        heelWith area =
                            abs (sailWith { sea = 1, sail = area, wind = gale, steer = Nothing } reach 10).heel
                    in
                    Expect.all
                        [ \_ -> Expect.greaterThan 1 (Physics.overpower 1 gale)
                        , \_ -> Expect.greaterThan (speedWith 1 gale) (speedWith 0.65 gale)
                        , \_ -> Expect.greaterThan (heelWith 0.65 + 3) (heelWith 1)
                        , \_ -> Expect.greaterThan (turnedWith 1 gale) (turnedWith 0.65 gale)
                        ]
                        ()
            , test "the sail eases to a new setting over a second or two" <|
                \_ ->
                    let
                        start =
                            Physics.initSailingState course

                        stepped n =
                            List.foldl
                                (\i s -> Physics.stepBoat { dt = 0.02, time = toFloat i * 0.02, steer = 0, throttle = 1, sea = 1, sail = 0.35 } course.wind Boats.default [] s)
                                start
                                (List.range 1 n)
                    in
                    Expect.all
                        [ \_ -> Expect.greaterThan 0.6 (stepped 10).sail
                        , \_ -> Expect.within (Expect.Absolute 0.05) 0.35 (stepped 200).sail
                        ]
                        ()
            ]
        , describe "Storms"
            [ test "fair weather is the course wind and the normal sea" <|
                \_ ->
                    let
                        now =
                            Weather.conditions course.wind (Weather.init Weather.stormProfile 42)
                    in
                    Expect.equal ( now.wind, now.sea, now.rain ) ( course.wind, 1, 0 )
            , test "storms raise the wind and the waves" <|
                \_ ->
                    let
                        windOf spell =
                            (Weather.conditions course.wind (developed spell)).wind.speed

                        seaOf spell =
                            (Weather.conditions course.wind (developed spell)).sea
                    in
                    Expect.all
                        [ \_ -> Expect.greaterThan (course.wind.speed * 1.5) (windOf Thunderstorm)
                        , \_ -> Expect.greaterThan (course.wind.speed * 1.3) (windOf Squall)
                        , \_ -> Expect.lessThan course.wind.speed (windOf Lull)
                        , \_ -> Expect.atLeast 2.2 (seaOf Thunderstorm)
                        , \_ -> Expect.greaterThan 1.4 (seaOf Squall)
                        , \_ -> Expect.lessThan 1 (seaOf Lull)
                        , \_ -> Expect.greaterThan (2 * peakWave 1) (peakWave (seaOf Thunderstorm))
                        ]
                        ()
            , test "storms start at random and end after a while" <|
                \_ ->
                    let
                        runs =
                            List.map (\seed -> spells seed 600) [ 1, 2, 3, 4, 5, 6, 7, 8 ]

                        storms =
                            List.concat runs |> List.filter (\( s, _ ) -> s /= Fair)

                        -- The last spell of a run may be cut short by the end of the run.
                        finished =
                            List.concatMap (List.reverse >> List.drop 1) runs
                    in
                    Expect.all
                        [ \_ -> Expect.equal True (List.all (\r -> List.any (\( s, _ ) -> s /= Fair) r) runs)
                        , \_ -> Expect.equal True (List.all (\( s, l ) -> s == Fair || l <= 26.2) finished)
                        , \_ -> Expect.equal True (List.all (\r -> List.head r |> Maybe.map (\( s, l ) -> s == Fair && l >= 9.9) |> Maybe.withDefault False) runs)
                        , \_ -> Expect.equal True (List.member Squall (List.map Tuple.first storms) && List.member Thunderstorm (List.map Tuple.first storms) && List.member Lull (List.map Tuple.first storms))
                        , \_ -> Expect.notEqual (spells 1 300) (spells 2 300)
                        ]
                        ()
            , test "a calm before the storm is always followed by a thunderstorm" <|
                \_ ->
                    let
                        pairs r =
                            List.map2 Tuple.pair r (List.drop 1 r)
                    in
                    List.range 1 12
                        |> List.concatMap (\seed -> pairs (List.map Tuple.first (spells seed 600)))
                        |> List.filter (\( a, _ ) -> a == Lull)
                        |> List.all (\( _, b ) -> b == Thunderstorm)
                        |> Expect.equal True
            , test "the same seed always gives the same weather" <|
                \_ ->
                    Expect.equal (spells 99 400) (spells 99 400)
            , test "lightning strikes in a thunderstorm, never in a squall" <|
                \_ ->
                    let
                        bolts w =
                            List.foldl
                                (\_ ( s, n ) ->
                                    let
                                        ( next, struck ) =
                                            Weather.step 0.02 s
                                    in
                                    ( next
                                    , if struck then
                                        n + 1

                                      else
                                        n
                                    )
                                )
                                ( w, 0 )
                                (List.range 1 1000)
                                |> Tuple.second
                    in
                    Expect.all
                        [ \_ -> Expect.atLeast 2 (bolts (developed Thunderstorm))
                        , \_ -> Expect.equal 0 (bolts (developed Squall))
                        ]
                        ()
            , test "every seat's course stays finishable in a thunderstorm that never ends" <|
                \_ ->
                    everySeat
                        (\seatCourse ->
                            let
                                reefed =
                                    raceIn seatCourse (developed Thunderstorm) 0.65 400

                                full =
                                    raceIn seatCourse (developed Thunderstorm) 1 400

                                fairRace =
                                    raceIn seatCourse (Weather.init Weather.stormProfile 1) 1 400
                            in
                            Expect.all
                                [ \_ -> Expect.equal (List.length seatCourse.waypoints) (List.length reefed.harboursVisited)
                                , \_ -> Expect.equal (List.length seatCourse.waypoints) (List.length full.harboursVisited)
                                , \_ -> Expect.atMost (SailsTest.referenceSeconds seatCourse * 3) reefed.elapsedSeconds
                                , \_ -> Expect.greaterThan fairRace.elapsedSeconds reefed.elapsedSeconds
                                ]
                                ()
                        )
            ]
        , describe "Islands, towns and treasure"
            [ test "every island is clear of every seat's route, bar 12 m into and out of a harbour on its own shore" <|
                \_ ->
                    let
                        -- A leg's end docks on an island: a harbour within 6 m of its shore.
                        docksOn ( px, pz ) isl =
                            sqrt ((px - isl.x) ^ 2 + (pz - isl.z) ^ 2) <= isl.radius + 6

                        -- The leg without the 12 m at each end that docks on the island.
                        trimmed ( ( ax, az ), ( bx, bz ) ) isl =
                            let
                                legLength =
                                    sqrt ((bx - ax) ^ 2 + (bz - az) ^ 2)

                                cut end =
                                    if docksOn end isl then
                                        12 / legLength

                                    else
                                        0

                                at t =
                                    ( ax + t * (bx - ax), az + t * (bz - az) )
                            in
                            ( at (cut ( ax, az )), at (1 - cut ( bx, bz )) )

                        -- 8 m clear of every island, but for the approach to
                        -- (and the way out of) a harbour on its shore, and
                        -- never as close as the rock the boat bumps into.
                        tooClose (( a, b ) as leg) isl =
                            let
                                ( ta, tb ) =
                                    trimmed leg isl
                            in
                            segmentDistance ( isl.x, isl.z ) ta tb < isl.radius + 8 || segmentDistance ( isl.x, isl.z ) a b <= isl.radius + 2
                    in
                    everySeat
                        (\seatCourse ->
                            seatCourse.islands
                                |> List.filter (\isl -> List.any (\leg -> tooClose leg isl) (legs seatCourse))
                                |> Expect.equal []
                        )
            , test "the start is in open water and every seat's harbours lie just off one island's shore, clear of the others" <|
                \_ ->
                    let
                        distance v isl =
                            sqrt ((Vec3.getX v - isl.x) ^ 2 + (Vec3.getZ v - isl.z) ^ 2)

                        offShore v isl =
                            distance v isl > isl.radius + 2 && distance v isl <= isl.radius + 6

                        docked v =
                            List.length (List.filter (offShore v) course.islands)
                                == 1
                                && List.all (\isl -> offShore v isl || distance v isl >= isl.radius + 10) course.islands
                    in
                    Expect.all
                        [ \_ ->
                            course.islands
                                |> List.filter (\isl -> distance course.startPosition isl < isl.radius + 10)
                                |> Expect.equal []
                        , \_ ->
                            everySeat
                                (\seatCourse ->
                                    seatCourse.waypoints
                                        |> List.filter (\wp -> not (docked wp.position))
                                        |> List.map .index
                                        |> Expect.equal []
                                )
                        ]
                        ()
            , test "towns stand on islands of the course and a treasure island has a chest" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.atLeast 1 (List.length course.towns)
                        , \_ -> Expect.equal True (List.all (\t -> List.member t.island course.islands) course.towns)
                        , \_ -> everySeat (\seatCourse -> Expect.atLeast 1 (List.length seatCourse.treasures))
                        , \_ ->
                            List.concatMap .treasures seatCourses
                                |> List.all
                                    (\t ->
                                        List.any
                                            (\isl ->
                                                let
                                                    d =
                                                        sqrt ((Vec3.getX t.position - isl.x) ^ 2 + (Vec3.getZ t.position - isl.z) ^ 2)
                                                in
                                                d < isl.radius && d + Physics.treasureReach > isl.radius + 2
                                            )
                                            course.islands
                                    )
                                |> Expect.equal True
                        ]
                        ()
            , test "towns have correct faction assignments for War of the Three Ensigns" <|
                \_ ->
                    Expect.all
                        [ \_ ->
                            course.towns
                                |> List.filter (\t -> t.name == "Smuggler's Reach")
                                |> List.map .faction
                                |> Expect.equal [ Just Pirates ]
                        , \_ ->
                            course.towns
                                |> List.filter (\t -> t.name == "Governor's Anchorage")
                                |> List.map .faction
                                |> Expect.equal [ Just BlueCoats ]
                        , \_ ->
                            course.towns
                                |> List.filter (\t -> t.name == "Port Royal Brick")
                                |> List.map .faction
                                |> Expect.equal [ Just RedCoats ]
                        , \_ ->
                            course.towns
                                |> List.filter (\t -> t.name == "Tortuga Cove")
                                |> List.map .faction
                                |> Expect.equal [ Nothing ]
                        ]
                        ()
            , test "faction standard models are valid LDraw files" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.equal True (String.startsWith "0 FILE" Scenery.pirateStandard)
                        , \_ -> Expect.equal True (String.contains "2335.dat" Scenery.pirateStandard)
                        , \_ -> Expect.equal True (String.startsWith "0 FILE" Scenery.blueCoatStandard)
                        , \_ -> Expect.equal True (String.contains "4589.dat" Scenery.blueCoatStandard)
                        , \_ -> Expect.equal True (String.startsWith "0 FILE" Scenery.redCoatStandard)
                        , \_ -> Expect.equal True (String.contains "2335.dat" Scenery.redCoatStandard)
                        ]
                        ()
            , test "on every seat's route the treasure can be reached and the course still finished" <|
                \_ ->
                    everySeat
                        (\seatCourse ->
                            let
                                ( progress, found ) =
                                    treasureHunt seatCourse 200
                            in
                            Expect.all
                                [ \_ -> Expect.equal (List.map .id seatCourse.treasures) (List.sort found)
                                , \_ -> Expect.equal (List.length seatCourse.waypoints) (List.length progress.harboursVisited)
                                , -- Every harbour docked at earned its coins.
                                  \_ -> Expect.equal (Coins.harbourDocked * List.length seatCourse.waypoints) progress.coins
                                ]
                                ()
                        )
            , test "each seat calls at the same harbours in its own order and ends at the final harbour" <|
                \_ ->
                    let
                        -- The island a harbour docks on: the one with the nearest shore.
                        dockedOn wp =
                            course.islands
                                |> List.map
                                    (\isl ->
                                        ( sqrt ((Vec3.getX wp.position - isl.x) ^ 2 + (Vec3.getZ wp.position - isl.z) ^ 2) - isl.radius
                                        , ( isl.x, isl.z )
                                        )
                                    )
                                |> List.sortBy Tuple.first
                                |> List.head
                                |> Maybe.map Tuple.second

                        order seatCourse =
                            List.map dockedOn seatCourse.waypoints

                        harbourSet seatCourse =
                            List.filterMap dockedOn seatCourse.waypoints |> List.sort

                        final seatCourse =
                            List.reverse seatCourse.waypoints
                                |> List.head
                                |> Maybe.map (\wp -> ( Vec3.getX wp.position, Vec3.getZ wp.position ))

                        positions seatCourse =
                            List.map (\wp -> ( Vec3.getX wp.position, Vec3.getZ wp.position )) seatCourse.waypoints

                        arch =
                            Archipelago.generate Archipelago.defaultMap

                        seat0 =
                            Archipelago.courseFor arch 0

                        seat1 =
                            Archipelago.courseFor arch 1
                    in
                    Expect.all
                        [ \_ -> Expect.atLeast 2 (Archipelago.routeCount arch)
                        , \_ -> Expect.notEqual (order seat0) (order seat1)
                        , \_ -> Expect.equal (harbourSet seat0) (harbourSet seat1)
                        , \_ ->
                            Expect.equal (List.length seatCourses)
                                (List.length
                                    (List.foldl
                                        (\c acc ->
                                            if List.member (order c) acc then
                                                acc

                                            else
                                                order c :: acc
                                        )
                                        []
                                        seatCourses
                                    )
                                )
                        , \_ ->
                            everySeat
                                (\seatCourse ->
                                    Expect.all
                                        [ \_ -> Expect.equal (harbourSet seat0) (harbourSet seatCourse)
                                        , \_ -> Expect.equal (List.length course.waypoints) (List.length seatCourse.waypoints)
                                        , \_ -> Expect.equal (List.range 0 (List.length seatCourse.waypoints - 1)) (List.map .index seatCourse.waypoints)
                                        , \_ -> Expect.equal (final course) (final seatCourse)
                                        , \_ -> Expect.equal seatCourse.id course.id
                                        ]
                                        ()
                                )
                        , \_ -> Expect.equal (positions seat0) (positions (Archipelago.courseFor arch (Archipelago.routeCount arch)))
                        , \_ -> Expect.equal (positions course) (positions seat0)
                        ]
                        ()
            , test "the scenery is built from catalog bricks and stands on the ground" <|
                \_ ->
                    let
                        catalogParts =
                            [ "3001.dat", "3003.dat", "3004.dat", "3005.dat", "3020.dat", "3024.dat", "3034.dat", "3037.dat", "3062b.dat", "3460.dat", "3957a.dat", "2335.dat", "6141.dat" ]

                        box =
                            Parser.parseFile "4 16 -10 0 -10 10 0 -10 10 24 10 -10 24 10"

                        cache =
                            catalogParts |> List.map (\n -> ( n, Loaded box )) |> Dict.fromList

                        parts piece =
                            Document.flattenedPlacements (Document.parse piece.ldraw) |> List.map .part

                        mesh piece =
                            ShipMesh.buildScenery Scenery.metersPerLdu (Document.parse piece.ldraw) cache
                    in
                    Expect.all
                        [ \_ -> Expect.equal [] (List.concatMap parts Scenery.all |> List.filter (\p -> not (List.member p catalogParts)))
                        , \_ -> Expect.equal True (List.all (\piece -> List.length (parts piece) >= 10) Scenery.all)
                        , \_ -> Expect.equal True (List.all (\piece -> (mesh piece).heightMeters > 2 && (mesh piece).lengthMeters < 20) Scenery.all)
                        ]
                        ()
            ]
        , describe "Anchor & Mooring"
            [ test "canDropAnchor requires being inside harbour radius at dockSpeed or slower" <|
                \_ ->
                    let
                        wp0 =
                            List.head course.waypoints
                                |> Maybe.withDefault { index = 0, position = Vec3.vec3 0 0 0, radius = 16 }

                        progress0 =
                            Physics.initProgress course

                        startState =
                            Physics.initSailingState course

                        atHarbourSlow =
                            { startState | position = wp0.position, speed = 1.0 }

                        atHarbourFast =
                            { startState | position = wp0.position, speed = 8.0 }

                        farAway =
                            { startState | position = Vec3.vec3 500 0 500, speed = 1.0 }
                    in
                    Expect.all
                        [ \_ -> Expect.equal True (Physics.canDropAnchor course.waypoints progress0 atHarbourSlow)
                        , \_ -> Expect.equal False (Physics.canDropAnchor course.waypoints progress0 atHarbourFast)
                        , \_ -> Expect.equal False (Physics.canDropAnchor course.waypoints progress0 farAway)
                        ]
                        ()
            , test "dropAnchorProgress immediately moors at any unvisited harbour in any order" <|
                \_ ->
                    let
                        progress0 =
                            Physics.initProgress course

                        startState =
                            Physics.initSailingState course

                        lastIndex =
                            List.length course.waypoints - 1

                        wp0 =
                            List.head course.waypoints
                                |> Maybe.withDefault { index = 0, position = Vec3.vec3 0 0 0, radius = 16 }

                        wpLast =
                            List.drop lastIndex course.waypoints
                                |> List.head
                                |> Maybe.withDefault { index = lastIndex, position = Vec3.vec3 0 0 0, radius = 16 }

                        ( p1, harbourLast ) =
                            Physics.dropAnchorProgress course.waypoints { startState | position = wpLast.position, speed = 0 } progress0

                        ( p2, harbour0 ) =
                            Physics.dropAnchorProgress course.waypoints { startState | position = wp0.position, speed = 0 } p1
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Just lastIndex) harbourLast
                        , \_ -> Expect.equal [ lastIndex ] p1.harboursVisited
                        , \_ -> Expect.equal (Just 0) harbour0
                        , \_ -> Expect.equal [ lastIndex, 0 ] p2.harboursVisited
                        , \_ -> Expect.equal (2 * Coins.harbourDocked) p2.coins
                        ]
                        ()
            , test "dropping anchor via DropAnchor sets anchored and hangs 92338 Chain 5 Links segments from the bow" <|
                \_ ->
                    let
                        sail0 =
                            Sail.initSail I18n.En Boats.default course True Nothing { available = False, enabled = False } 1280 720

                        ( anchoredModel, _ ) =
                            Sail.update Sail.DropAnchor sail0

                        ( weighedModel, _ ) =
                            Sail.update Sail.DropAnchor anchoredModel

                        ctx =
                            Ocean.makeCtx { eye = Vec3.vec3 0 10 20, target = Vec3.vec3 0 0 0 } 1.0 800 600

                        dummyEntity =
                            Ocean.propEntity ctx Mat4.identity (Vec3.vec3 1 1 1) (WebGL.triangles [])

                        draw =
                            { prop =
                                \name _ _ ->
                                    if name == "92338-f1.dat" then
                                        [ dummyEntity ]

                                    else
                                        []
                            , fitted = \_ _ _ _ -> []
                            }

                        unanchoredBoat =
                            { mesh = Nothing
                            , state = sail0.state
                            , sailTint = Nothing
                            , isGhost = False
                            , anchored = sail0.anchored
                            , scale = 1
                            }

                        anchoredBoat =
                            { mesh = Nothing
                            , state = anchoredModel.state
                            , sailTint = Nothing
                            , isGhost = False
                            , anchored = anchoredModel.anchored
                            , scale = 1
                            }
                    in
                    Expect.all
                        [ \_ -> Expect.equal True anchoredModel.anchored
                        , \_ -> Expect.equal False weighedModel.anchored
                        , \_ -> Expect.equal 0 (List.length (Render.anchorChainEntities ctx draw unanchoredBoat))
                        , \_ -> Expect.atLeast 2 (List.length (Render.anchorChainEntities ctx draw anchoredBoat))
                        ]
                        ()
            , test "dropping anchor lowers the sail and weighing it raises the sail to its default level" <|
                \_ ->
                    let
                        sail0 =
                            Sail.initSail I18n.En Boats.default course True Nothing { available = False, enabled = False } 1280 720

                        ( anchoredModel, _ ) =
                            Sail.update Sail.DropAnchor sail0

                        ( weighedModel, _ ) =
                            Sail.update Sail.DropAnchor anchoredModel
                    in
                    Expect.all
                        [ \_ -> Expect.equal 0 anchoredModel.sailLevel
                        , \_ -> Expect.equal Physics.defaultSailLevel weighedModel.sailLevel
                        ]
                        ()
            ]
        , describe "Arena border"
            [ test "sailing into the outer 25 m margin softly turns the bow inward without bumping" <|
                \_ ->
                    let
                        arena =
                            { x = 0, z = 0, radius = 300 }

                        base =
                            Physics.initSailingState course

                        start =
                            { base | heading = 45, position = Vec3.vec3 210 0 210 }

                        -- Distance sqrt(210^2 + 210^2) ~= 296.98 m (inside 275..300 m margin),
                        -- heading 45 deg (straight outward).
                        after =
                            Physics.keepInArena 0.25 arena start
                    in
                    Expect.all
                        [ \_ -> Expect.equal False after.bumped
                        , \_ -> Expect.greaterThan 0 (abs (Physics.angleDiff after.heading start.heading))
                        , \_ ->
                            -- Heading should move closer to inward (-135 / 225 deg) than 45 deg.
                            Expect.lessThan
                                (abs (Physics.angleDiff 225 start.heading))
                                (abs (Physics.angleDiff 225 after.heading))
                        ]
                        ()
            , test "heading inward inside the border margin leaves the course undisturbed" <|
                \_ ->
                    let
                        arena =
                            { x = 0, z = 0, radius = 300 }

                        base =
                            Physics.initSailingState course

                        start =
                            { base | heading = 225, position = Vec3.vec3 210 0 210 }

                        after =
                            Physics.keepInArena 0.25 arena start
                    in
                    Expect.all
                        [ \_ -> Expect.equal False after.bumped
                        , \_ -> Expect.within (Expect.Absolute 1.0e-6) start.heading after.heading
                        ]
                        ()
            , test "crossing beyond the arena radius still clamps position to the edge" <|
                \_ ->
                    let
                        arena =
                            { x = 0, z = 0, radius = 300 }

                        base =
                            Physics.initSailingState course

                        start =
                            { base | heading = 90, position = Vec3.vec3 320 0 0 }

                        after =
                            Physics.keepInArena 0.1 arena start

                        p =
                            Vec3.toRecord after.position
                    in
                    Expect.all
                        [ \_ -> Expect.equal True after.bumped
                        , \_ -> Expect.within (Expect.Absolute 1.0e-3) 300 (sqrt (p.x * p.x + p.z * p.z))
                        ]
                        ()
            ]
        ]
