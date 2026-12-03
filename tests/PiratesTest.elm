module PiratesTest exposing (suite)

{-| Pirate ships: where they patrol (seeded, clear of the harbours, the
start, the islands and each other, so the course can always be finished),
what kinds and sizes they come in, how they
move (round their circle at a steady speed, facing the way they go), and
what they do in a race (board a boat that comes close, sink when hit).
-}

import Dict
import Expect
import Game.MapParams as MapParams
import I18n exposing (Language(..))
import Math.Vector3 as Vec3
import Pages.Sail as Sail exposing (SailModel, SailMsg(..))
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.Physics as Physics
import Sails.Pirates as Pirates exposing (Pirate)
import Sails.Types exposing (Course, Faction(..))
import Test exposing (Test, describe, test)


course : Sails.Types.Course
course =
    Archipelago.defaultCourse


seeds : List Int
seeds =
    [ 1, 2, 3, 42, 777, 12345, 99991, 2024 ]


times : List Float
times =
    List.map (\i -> toFloat i * 0.5) (List.range 0 240)


flat : Vec3.Vec3 -> ( Float, Float )
flat v =
    let
        r =
            Vec3.toRecord v
    in
    ( r.x, r.z )


dist : ( Float, Float ) -> ( Float, Float ) -> Float
dist ( ax, az ) ( bx, bz ) =
    sqrt ((ax - bx) ^ 2 + (az - bz) ^ 2)


everywhere : (( Float, Float ) -> Bool) -> Bool
everywhere ok =
    List.all
        (\seed ->
            List.all
                (\p -> List.all (\t -> ok (flat (Pirates.stateAt t p).position)) times)
                (Pirates.fleet seed course)
        )
        seeds


fresh : SailModel
fresh =
    Sail.initSail En Boats.default course True Nothing { available = False, enabled = False } 800 600


{-| Under way, with the boat moved onto a pirate's track at the time of the
next frame.
-}
alongside : Pirate -> SailModel
alongside p =
    moveOnto p (racing fresh)


moveOnto : Pirate -> SailModel -> SailModel
moveOnto p m =
    let
        s =
            m.state
    in
    { m | state = { s | position = (Pirates.stateAt (m.simTime + frame) p).position, speed = 0 } }


{-| The frame in which a cannon ball, dropped just above the pirate, comes
down on it.
-}
hitOnce : Pirate -> SailModel -> SailModel
hitOnce p m =
    let
        at =
            (Pirates.stateAt (m.simTime + frame) p).position

        ball =
            { id = 99, sourceSlot = 1, position = Vec3.add at (Vec3.vec3 0 1.5 0), velocity = Vec3.vec3 0 0 0, age = 0 }
    in
    step { m | cannonballs = [ ball ] }


{-| `n` cannon balls, one a frame, each coming down on the pirate.
-}
hits : Int -> Pirate -> SailModel -> SailModel
hits n p m =
    List.foldl (\_ x -> hitOnce p x) m (List.range 1 n)


racing : SailModel -> SailModel
racing m =
    -- Sail on for a little over 3 s (the race starts at once).
    List.foldl (\_ x -> step x) m (List.range 1 200)


frame : Float
frame =
    1 / 60


step : SailModel -> SailModel
step m =
    Tuple.first (Sail.update (Tick (frame * 1000)) m)


{-| Every kind of patrol ship, largest first.
-}
allKinds : List Pirates.ShipKind
allKinds =
    [ Pirates.Frigate, Pirates.Corvette, Pirates.Sloop ]


suite : Test
suite =
    describe "Pirates"
        [ describe "placement"
            [ test "a race has six pirates (it had three) on six different patrol spots" <|
                \_ ->
                    Expect.equal ( 6, [ 6, 6, 6 ] )
                        ( Pirates.fleetSize
                        , List.map (\s -> Pirates.fleet s course |> List.map .id |> List.sortBy identity |> dedupe |> List.length) [ 1, 42, 2024 ]
                        )
            , test "two pirates' circles keep apart, so they never sail into each other" <|
                \_ ->
                    seeds
                        |> List.all
                            (\s ->
                                let
                                    ships =
                                        Pirates.fleet s course
                                in
                                List.all
                                    (\a ->
                                        List.all
                                            (\b -> a.id == b.id || dist ( a.centreX, a.centreZ ) ( b.centreX, b.centreZ ) >= Pirates.patrolSeparation)
                                            ships
                                    )
                                    ships
                                    && Pirates.patrolSeparation
                                    >= 2
                                    * 9
                                    + 2
                                    * Pirates.collisionRadius Pirates.Frigate
                            )
                        |> Expect.equal True
            , test "the same seed gives the same pirates" <|
                \_ -> Expect.equal (Pirates.fleet 42 course) (Pirates.fleet 42 course)
            , test "different seeds give different fleets" <|
                \_ ->
                    seeds
                        |> List.map (\s -> Pirates.fleet s course)
                        |> dedupe
                        |> List.length
                        |> Expect.atLeast 3
            , test "on every seat's route of many maps, the whole fleet finds room to patrol" <|
                \_ ->
                    sweepCourses
                        |> List.filter (\c -> List.any (\seed -> List.length (Pirates.fleet seed c) < Pirates.fleetSize) [ 1, 42 ])
                        |> List.map .id
                        |> Expect.equal []
            , test "a pirate never comes near a harbour's mooring circle" <|
                \_ ->
                    everywhere
                        (\pos -> List.all (\w -> dist pos (flat w.position) >= w.radius + Pirates.harbourClearance - 0.01) course.waypoints)
                        |> Expect.equal True
            , test "a pirate never comes near the start" <|
                \_ ->
                    everywhere (\pos -> dist pos (flat course.startPosition) >= Physics.harbourRadius + Pirates.harbourClearance - 0.01)
                        |> Expect.equal True
            , test "a pirate never sails onto an island" <|
                \_ ->
                    everywhere (\pos -> List.all (\i -> dist pos ( i.x, i.z ) > i.radius) course.islands)
                        |> Expect.equal True
            , test "each patrol is centred on a leg it guards (a quarter, half or three quarters along), so it crosses the route" <|
                \_ ->
                    let
                        harbours =
                            List.map (.position >> flat) course.waypoints

                        spots =
                            List.map2
                                (\( ax, az ) ( bx, bz ) -> List.map (\f -> ( ax + (bx - ax) * f, az + (bz - az) * f )) [ 0.25, 0.5, 0.75 ])
                                harbours
                                (List.drop 1 harbours)
                                |> List.concat
                    in
                    Pirates.patrolRoutes course
                        |> List.all (\p -> List.any (\q -> dist q ( p.centreX, p.centreZ ) < 1.0e-6) spots)
                        |> Expect.equal True
            ]
        , describe "movement"
            [ test "a pirate keeps to its circle" <|
                \_ ->
                    Pirates.fleet 7 course
                        |> List.all (\p -> List.all (\t -> abs (dist (flat (Pirates.stateAt t p).position) ( p.centreX, p.centreZ ) - p.radius) < 0.001) times)
                        |> Expect.equal True
            , test "a pirate sails at its steady speed" <|
                \_ ->
                    Pirates.fleet 7 course
                        |> List.all
                            (\p ->
                                let
                                    a =
                                        Pirates.stateAt 3 p

                                    b =
                                        Pirates.stateAt 3.01 p
                                in
                                abs (dist (flat a.position) (flat b.position) / 0.01 - a.speed) < 0.01 && a.speed > 3 && a.speed < 7
                            )
                        |> Expect.equal True
            , test "a pirate faces the way it sails" <|
                \_ ->
                    Pirates.fleet 7 course
                        |> List.all
                            (\p ->
                                let
                                    a =
                                        Pirates.stateAt 5 p

                                    ( ax, az ) =
                                        flat a.position

                                    ( bx, bz ) =
                                        flat (Pirates.stateAt 5.01 p).position

                                    moving =
                                        atan2 (bx - ax) (bz - az) * 180 / pi
                                in
                                abs (Physics.angleDiff moving a.heading) < 1
                            )
                        |> Expect.equal True
            , test "a pirate is back where it started after a lap" <|
                \_ ->
                    Pirates.fleet 7 course
                        |> List.all (\p -> dist (flat (Pirates.stateAt 2 p).position) (flat (Pirates.stateAt (2 + p.lapSeconds) p).position) < 0.001)
                        |> Expect.equal True
            ]
        , describe "in a race"
            [ test "the race's pirates are the fleet of its seed" <|
                \_ -> Expect.equal ( 6, Pirates.fleetSize ) ( List.length fresh.pirates, List.length fresh.pirates )
            , test "a pirate alongside boards the boat: one hit's damage, then a pause" <|
                \_ ->
                    case fresh.pirates of
                        p :: _ ->
                            let
                                start =
                                    alongside p

                                boarded =
                                    step start

                                again =
                                    step (moveOnto p boarded)
                            in
                            Expect.equal ( True, True, False )
                                ( boarded.hull.health < start.hull.health
                                , boarded.pirateCooldown > 0
                                , again.hull.health < boarded.hull.health - 1
                                )

                        [] ->
                            Expect.fail "no pirates"
            , test "a cannon ball that hits a pirate sinks it and counts as a ship sunk" <|
                \_ ->
                    case fresh.pirates of
                        p :: _ ->
                            let
                                m =
                                    racing fresh

                                -- One hit short of sinking it still floats.
                                almost =
                                    hits (Pirates.hitsToSink - 1) p m

                                hit =
                                    hitOnce p almost
                            in
                            Expect.equal ( ( [], m.progress.shipsSunk ), ( [ p.id ], m.progress.shipsSunk + 1 ) )
                                ( ( almost.piratesSunk, almost.progress.shipsSunk ), ( hit.piratesSunk, hit.progress.shipsSunk ) )

                        [] ->
                            Expect.fail "no pirates"
            , test "sailing again brings sunk pirates back" <|
                \_ ->
                    Sail.update RestartCourse { fresh | piratesSunk = [ 0, 1 ] }
                        |> Tuple.first
                        |> .piratesSunk
                        |> Expect.equal []
            ]
        , describe "factions"
            [ test "every race has ships from all three factions" <|
                \_ ->
                    seeds
                        |> List.all
                            (\s ->
                                let
                                    factions =
                                        Pirates.fleet s course |> List.map .faction
                                in
                                List.member Pirates factions
                                    && List.member BlueCoats factions
                                    && List.member RedCoats factions
                            )
                        |> Expect.equal True
            , test "each faction ship has its distinctive sail tint" <|
                \_ ->
                    let
                        fleet =
                            Pirates.fleet 42 course

                        tintOf f =
                            fleet
                                |> List.filter (\p -> p.faction == f)
                                |> List.head
                                |> Maybe.map Pirates.sailTint
                    in
                    Expect.equal
                        ( Just (Vec3.vec3 0.08 0.08 0.1)
                        , Just (Vec3.vec3 0.12 0.38 0.85)
                        , Just (Vec3.vec3 0.82 0.16 0.12)
                        )
                        ( tintOf Pirates, tintOf BlueCoats, tintOf RedCoats )
            , test "every race has ships of all three kinds, two of each, and each faction two different kinds" <|
                \_ ->
                    seeds
                        |> List.all
                            (\s ->
                                let
                                    ships =
                                        Pirates.fleet s course

                                    count k =
                                        List.length (List.filter (\p -> p.kind == k) ships)

                                    kindsOf f =
                                        ships |> List.filter (\p -> p.faction == f) |> List.map .kind |> dedupe |> List.length
                                in
                                List.map count allKinds
                                    == [ 2, 2, 2 ]
                                    && List.map kindsOf [ Pirates, BlueCoats, RedCoats ]
                                    == [ 2, 2, 2 ]
                            )
                        |> Expect.equal True
            , test "frigates and corvettes are drawn as frigates, sloops as sloops, all at the player's brick scale" <|
                \_ ->
                    let
                        shipOf k =
                            Pirates.fleet 42 course
                                |> List.filter (\p -> p.kind == k)
                                |> List.head
                                |> Maybe.map Pirates.shipNameFor
                    in
                    Expect.equal
                        ( [ Just "npc:frigate", Just "npc:frigate", Just "npc:sloop" ], [ 1, 1, 1 ] )
                        ( List.map shipOf allKinds, List.map Pirates.shipScale allKinds )
            , test "a bigger ship is bigger to bump into, to hit and to be boarded by" <|
                \_ ->
                    let
                        -- Frigates and corvettes share the frigate model at
                        -- the same scale, so they are the same size.
                        shrinking f =
                            case List.map f allKinds of
                                [ a, b, c ] ->
                                    a == b && b > c

                                _ ->
                                    False
                    in
                    Expect.equal ( True, True, True )
                        ( shrinking Pirates.collisionRadius
                        , shrinking Pirates.hitRadius
                        , shrinking Pirates.boardingRange
                            && List.all (\k -> Pirates.boardingRange k > Physics.boatRadius + Pirates.collisionRadius k) allKinds
                        )
            , test "a ball comes down on a pirate of every kind and sinks it" <|
                \_ ->
                    let
                        m =
                            racing fresh

                        sinks p =
                            (hits Pirates.hitsToSink p m).piratesSunk == [ p.id ]

                        oneOf k =
                            List.filter (\p -> p.kind == k) fresh.pirates |> List.take 1
                    in
                    List.concatMap oneOf allKinds
                        |> List.map sinks
                        |> Expect.equal [ True, True, True ]
            , test "each faction is assigned the patrol near its island" <|
                \_ ->
                    let
                        fleet =
                            Pirates.fleet 42 course

                        distTo ( ix, iz ) p =
                            sqrt ((p.centreX - ix) ^ 2 + (p.centreZ - iz) ^ 2)

                        home f =
                            Physics.factionTown course f
                                |> Maybe.map (\t -> ( t.island.x, t.island.z ))
                                |> Maybe.withDefault ( 0, 0 )

                        -- The first ship each faction places (the Pirates'
                        -- frigate, the Blue Coats' sloop, the Red Coats'
                        -- corvette) takes a spot near home.
                        firstOf f k =
                            fleet |> List.filter (\p -> p.faction == f && p.kind == k) |> List.head

                        pirateShip =
                            firstOf Pirates Pirates.Frigate

                        blueCoatsShip =
                            firstOf BlueCoats Pirates.Sloop

                        redCoatsShip =
                            firstOf RedCoats Pirates.Corvette
                    in
                    case ( pirateShip, blueCoatsShip, redCoatsShip ) of
                        ( Just p, Just b, Just r ) ->
                            Expect.equal ( True, True, True )
                                ( distTo (home Pirates) p <= distTo (home BlueCoats) p && distTo (home Pirates) p <= distTo (home RedCoats) p
                                , distTo (home BlueCoats) b <= distTo (home Pirates) b && distTo (home BlueCoats) b <= distTo (home RedCoats) b
                                , distTo (home RedCoats) r <= distTo (home Pirates) r && distTo (home RedCoats) r <= distTo (home BlueCoats) r
                                )

                        _ ->
                            Expect.fail "Missing faction patrol ships"
            , test "sunk pirate schedules respawn and respawns after respawnSeconds when >= 50 m away" <|
                \_ ->
                    case List.head fresh.pirates of
                        Nothing ->
                            Expect.fail "no pirates"

                        Just p ->
                            let
                                m =
                                    racing fresh

                                sunkModel =
                                    hits Pirates.hitsToSink p m

                                scheduledAt =
                                    Dict.get p.id sunkModel.pirateRespawnAt

                                farPos =
                                    Vec3.vec3 5000 0 5000

                                boatState =
                                    sunkModel.state

                                nearPos =
                                    (Pirates.stateAt (sunkModel.simTime + Pirates.respawnSeconds + 0.1) p).position

                                -- Still within 50 m after respawnSeconds: stays sunk
                                ( afterNearTick, _ ) =
                                    Sail.update (Tick 0.1)
                                        { sunkModel
                                            | simTime = sunkModel.simTime + Pirates.respawnSeconds
                                            , anchored = True
                                            , state = { boatState | position = nearPos, speed = 0 }
                                        }

                                -- Moved >= 50 m away after respawnSeconds: respawns and clears hits
                                ( afterFarTick, _ ) =
                                    Sail.update (Tick 0.1)
                                        { sunkModel
                                            | simTime = sunkModel.simTime + Pirates.respawnSeconds
                                            , anchored = True
                                            , state = { boatState | position = farPos, speed = 0 }
                                        }
                            in
                            Expect.all
                                [ \_ -> Expect.equal 150.0 Pirates.respawnSeconds
                                , \_ -> Expect.equal (Just (sunkModel.simTime + Pirates.respawnSeconds)) scheduledAt
                                , \_ -> Expect.equal True (List.member p.id sunkModel.piratesSunk)
                                , \_ -> Expect.equal True (List.member p.id afterNearTick.piratesSunk)
                                , \_ -> Expect.equal False (List.member p.id afterFarTick.piratesSunk)
                                , \_ -> Expect.equal Nothing (Dict.get p.id afterFarTick.pirateRespawnAt)
                                , \_ -> Expect.equal Nothing (Dict.get (Pirates.shipSlot p.id) afterFarTick.pirateHits)
                                ]
                                ()
            ]
        ]


{-| Every seat's course of 25 maps of each biome.
-}
sweepCourses : List Course
sweepCourses =
    MapParams.allBiomes
        |> List.concatMap (\b -> List.map (\seed -> MapParams.resolve { biome = MapParams.Exactly b, season = MapParams.Any, weather = MapParams.Any, seed = seed }) (List.range 1 25))
        |> List.concatMap (Archipelago.generate >> Archipelago.seatCourses)


dedupe : List a -> List a
dedupe xs =
    List.foldl
        (\x acc ->
            if List.member x acc then
                acc

            else
                acc ++ [ x ]
        )
        []
        xs
