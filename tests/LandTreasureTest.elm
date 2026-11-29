module LandTreasureTest exposing (suite)

{-| The land treasure (`Sails.LandParty.landTreasures`): one red X on the
grass of every island that is not a skerry, the same on every call for a
map, clear of the dressing and out of the boat's reach; the party on foot
digs one up once (`collectLandTreasure`), the boat never does, and a new
start forgets what was dug up (`CourseProgress.landFound`); the X is a
bonus outside the star rating, and the HUD points only to an X on the
party's island.
-}

import Expect
import I18n exposing (Language(..))
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Pages.Sail as Sail exposing (SailModel, SailMsg(..))
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.Coins as Coins
import Sails.Ending as Ending
import Sails.HUD as HUD
import Sails.IslandDressing as Dressing
import Sails.IslandMesh as IslandMesh
import Sails.LandParty as LandParty exposing (LandTreasure, Party(..), Stage(..))
import Sails.Physics as Physics
import Sails.Pirates as Pirates
import Sails.Types exposing (Course, IslandRole(..))
import Test exposing (Test, describe, test)


courses : List Course
courses =
    let
        base =
            Archipelago.defaultMap
    in
    Archipelago.defaultCourse
        :: List.map (\seed -> Archipelago.courseFor (Archipelago.generate { base | seed = seed }) 0) [ 3, 11, 42 ]


withMeshes : List ( Course, IslandMesh.CourseMesh )
withMeshes =
    List.map (\c -> ( c, IslandMesh.forCourse c )) courses


flat : Vec3 -> { x : Float, z : Float }
flat v =
    { x = Vec3.getX v, z = Vec3.getZ v }


radiusOn : { a | x : Float, z : Float } -> Vec3 -> Float
radiusOn isl p =
    sqrt ((Vec3.getX p - isl.x) ^ 2 + (Vec3.getZ p - isl.z) ^ 2)


{-| Every X of every test map with its island's meshes.
-}
everyX : List ( LandTreasure, IslandMesh.IslandMeshes )
everyX =
    List.concatMap
        (\( _, meshes ) ->
            LandParty.landTreasures meshes
                |> List.filterMap (\t -> List.head (List.drop t.island meshes) |> Maybe.map (Tuple.pair t))
        )
        withMeshes


fresh : SailModel
fresh =
    Sail.initSail En Boats.default Archipelago.defaultCourse True Nothing Nothing { available = False, enabled = False } 800 600


firstX : LandTreasure
firstX =
    LandParty.landTreasures (IslandMesh.forCourse fresh.course)
        |> List.head
        |> Maybe.withDefault { id = -1, island = -1, position = vec3 0 0 0 }


standingOn : LandTreasure -> Stage -> LandParty.Shore
standingOn t stage =
    { island = t.island
    , stage = stage
    , position = t.position
    , heading = 0
    , speed = 0
    , landingSpot = t.position
    , sinceLanded = 10
    , landFrom = t.position
    , returnTo = t.position
    }


tick : SailModel -> SailModel
tick m =
    Tuple.first (Sail.update (Tick 20) m)


suite : Test
suite =
    describe "Sails.LandParty land treasure"
        [ test "one X on every island but the skerries, none on a skerry" <|
            \_ ->
                withMeshes
                    |> List.map
                        (\( c, meshes ) ->
                            ( List.map .island (LandParty.landTreasures meshes)
                            , c.islands |> List.indexedMap Tuple.pair |> List.filter (\( _, i ) -> i.role /= Skerry) |> List.map Tuple.first
                            )
                        )
                    |> List.filter (\( got, want ) -> got /= want || List.isEmpty want)
                    |> Expect.equal []
        , test "the same X marks for the same map on every call" <|
            \_ ->
                withMeshes
                    |> List.map
                        (\( c, meshes ) ->
                            ( List.map (.position >> flat) (LandParty.landTreasures meshes)
                            , List.map (.position >> flat) (LandParty.landTreasures (IslandMesh.forCourse c))
                            )
                        )
                    |> List.filter (\( a, b ) -> a /= b)
                    |> Expect.equal []
        , test "the same X marks on every seat's course of a map" <|
            \_ ->
                let
                    arch =
                        Archipelago.generate Archipelago.defaultMap

                    marks seat =
                        IslandMesh.forCourse (Archipelago.courseFor arch seat)
                            |> LandParty.landTreasures
                            |> List.map (.position >> flat)
                in
                Expect.equal (marks 0) (marks 1)
        , test "every X lies on the grass band, inland of the beach and outside the summit" <|
            \_ ->
                everyX
                    |> List.filter
                        (\( t, m ) ->
                            let
                                ( rIn, rOut ) =
                                    Dressing.grassBand m.island

                                r =
                                    radiusOn m.island t.position
                            in
                            r < rIn || r > rOut || Vec3.getY t.position /= Physics.grassHeight m.island
                        )
                    |> List.map (Tuple.first >> .id)
                    |> Expect.equal []
        , test "every X's drawn footprint lies on the flat grass band" <|
            \_ ->
                everyX
                    |> List.filter
                        (\( t, m ) ->
                            let
                                ( rIn, rOut ) =
                                    Dressing.grassBand m.island
                            in
                            LandParty.landXFootprint
                                |> List.any
                                    (\( dx, dz ) ->
                                        let
                                            r =
                                                radiusOn m.island (Vec3.add t.position (vec3 dx 0 dz))
                                        in
                                        r < rIn || r > rOut
                                    )
                        )
                    |> List.map (Tuple.first >> .id)
                    |> Expect.equal []
        , test "the clearance is the drawn X's corner reach" <|
            \_ ->
                LandParty.landXFootprint
                    |> List.map (\( dx, dz ) -> sqrt (dx * dx + dz * dz))
                    |> List.maximum
                    |> Maybe.map (\reach -> abs (reach - LandParty.landTreasureClearance) < 1.0e-9)
                    |> Expect.equal (Just True)
        , test "every X keeps clear of the island's dressing items" <|
            \_ ->
                everyX
                    |> List.filter
                        (\( t, m ) ->
                            List.any
                                (\it -> sqrt ((Vec3.getX t.position - it.spot.x) ^ 2 + (Vec3.getZ t.position - it.spot.z) ^ 2) < 0.5 * it.reach + LandParty.landTreasureClearance)
                                m.items
                        )
                    |> List.map (Tuple.first >> .id)
                    |> Expect.equal []
        , test "no X is within the party's reach of water the boat can sail" <|
            \_ ->
                -- The boat's centre comes no nearer an island's centre
                -- than its radius plus `Physics.boatRadius`.
                everyX
                    |> List.filter (\( t, m ) -> m.island.radius + Physics.boatRadius - radiusOn m.island t.position <= LandParty.landTreasureReach)
                    |> List.map (Tuple.first >> .id)
                    |> Expect.equal []
        , test "on the hub and harbour isles no X is within a sea chest's reach of the boat" <|
            \_ ->
                everyX
                    |> List.filter (\( _, m ) -> m.island.role == Hub || m.island.role == HarbourIsle)
                    |> List.filter (\( t, m ) -> m.island.radius + Physics.boatRadius - radiusOn m.island t.position <= Physics.treasureReach)
                    |> List.map (Tuple.first >> .id)
                    |> Expect.equal []
        , describe "collectLandTreasure"
            [ test "walking onto an X pays a chest once and records it" <|
                \_ ->
                    let
                        start =
                            Physics.initProgress fresh.course

                        party =
                            Ashore (standingOn firstX OnFoot)

                        ( once, dug ) =
                            LandParty.collectLandTreasure party [ firstX ] start

                        ( twice, dugAgain ) =
                            LandParty.collectLandTreasure party [ firstX ] once
                    in
                    Expect.equal
                        ( ( once.coins, once.landFound, List.length dug ), ( twice.coins, twice.landFound, List.length dugAgain ) )
                        ( ( start.coins + Coins.treasureChest, [ firstX.id ], 1 ), ( start.coins + Coins.treasureChest, [ firstX.id ], 0 ) )
            , test "not while still landing or returning" <|
                \_ ->
                    [ Landing, Returning ]
                        |> List.map (\stage -> LandParty.collectLandTreasure (Ashore (standingOn firstX stage)) [ firstX ] (Physics.initProgress fresh.course) |> Tuple.second |> List.length)
                        |> Expect.equal [ 0, 0 ]
            , test "not from just beyond the reach" <|
                \_ ->
                    let
                        shore =
                            standingOn firstX OnFoot
                    in
                    LandParty.collectLandTreasure (Ashore { shore | position = Vec3.add firstX.position (vec3 (LandParty.landTreasureReach + 0.1) 0 0) }) [ firstX ] (Physics.initProgress fresh.course)
                        |> Tuple.second
                        |> Expect.equal []
            , test "a land X does not stand in for a missed sea chest in the stars" <|
                \_ ->
                    let
                        target =
                            Coins.courseTargetWith Pirates.fleetSize fresh.course

                        -- Everything at sea but one chest, then the X dug up:
                        -- as many coins as the target, but not from the sea.
                        missedChest =
                            Physics.initProgress fresh.course
                                |> (\p -> { p | coins = target - Coins.treasureChest, finished = True })

                        ( withX, _ ) =
                            LandParty.collectLandTreasure (Ashore (standingOn firstX OnFoot)) [ firstX ] missedChest

                        ending progress =
                            Ending.start { coinTarget = target, personalBest = Nothing } progress
                    in
                    Expect.equal
                        ( ( (ending withX).score, (ending withX).stars ), (ending missedChest).stars, (ending { missedChest | coins = target }).stars )
                        ( ( target, (ending missedChest).stars ), 2, 3 )
            , test "the party aboard (the boat on the X) never digs it up" <|
                \_ ->
                    LandParty.collectLandTreasure Aboard [ firstX ] (Physics.initProgress fresh.course)
                        |> Tuple.second
                        |> Expect.equal []
            ]
        , describe "on the voyage page"
            [ test "the boat right over an X does not collect it" <|
                \_ ->
                    let
                        state =
                            fresh.state

                        -- An island's shore keeps the boat off a real X, so
                        -- this X lies right under the boat on the open sea.
                        underBoat =
                            { firstX | position = state.position }

                        after =
                            tick { fresh | state = { state | speed = 0 }, landTreasures = [ underBoat ] }
                    in
                    -- The boat is still within the party's reach of the X
                    -- after the frame, so only the rule keeps it from digging.
                    Expect.equal
                        ( Physics.horizontalDistance after.state.position underBoat.position <= LandParty.landTreasureReach, after.progress.landFound )
                        ( True, [] )
            , test "the party on foot on an X digs it up for a chest's coins" <|
                \_ ->
                    let
                        dug =
                            tick { fresh | landParty = Ashore (standingOn firstX OnFoot), anchored = True }
                    in
                    Expect.equal ( dug.progress.landFound, dug.progress.coins ) ( [ firstX.id ], fresh.progress.coins + Coins.treasureChest )
            , test "a restart forgets the X marks dug up" <|
                \_ ->
                    let
                        dug =
                            tick { fresh | landParty = Ashore (standingOn firstX OnFoot), anchored = True }
                    in
                    Expect.equal
                        ( dug.progress.landFound, (Tuple.first (Sail.update RestartCourse dug)).progress.landFound )
                        ( [ firstX.id ], [] )
            , test "ashore, the HUD points to the X still to dig up" <|
                \_ ->
                    let
                        shore =
                            standingOn firstX OnFoot

                        away =
                            { fresh | landParty = Ashore { shore | position = Vec3.add firstX.position (vec3 20 0 0) }, anchored = True }
                    in
                    Sail.buildHudGoals away
                        |> List.filter (\g -> g.kind == HUD.TreasureGoal)
                        |> List.map (.distanceM >> round)
                        |> Expect.equal [ 20 ]
            , test "ashore, once this island's X is dug up, the HUD points to no X on another island" <|
                \_ ->
                    let
                        shore =
                            standingOn firstX OnFoot

                        dug =
                            { fresh | landParty = Ashore { shore | position = Vec3.add firstX.position (vec3 2 0 0) }, anchored = True }
                                |> (\m -> { m | progress = (\p -> { p | landFound = [ firstX.id ] }) m.progress })

                        elsewhere =
                            List.filter (\t -> t.island /= firstX.island) dug.landTreasures
                    in
                    Expect.equal
                        ( List.isEmpty elsewhere, Sail.buildHudGoals dug |> List.filter (\g -> g.kind == HUD.TreasureGoal) )
                        ( False, [] )
            ]
        ]
