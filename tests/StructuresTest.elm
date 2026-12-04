module StructuresTest exposing (suite)

{-| Buildings and piers that can be shot down (`Sails.Structures`): the
durability table, cannon balls wearing a structure down until it falls and
leaves its island's dressing (or, for a town pier, bursts into bricks), the
patrol ships' balls hitting buildings only, a fallen house leaving an empty
plot and a player's building shot down leaving its plot empty again (both
to be built on, and saved with the voyage as built), and the cannons choosing a
structure in range only while no ship is (the player's built cannons with a
raised lob onto a building up on an island, the patrol ships at the
nearest rival building in their reach).
-}

import Dict
import Expect
import Game.BrickProps as BrickProps
import I18n exposing (Language(..))
import LDraw.Document as Document
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Pages.Sail as Sail exposing (SailModel, SailMsg(..))
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.Harbours as Harbours
import Sails.IslandDressing as Dressing exposing (PlotPlan)
import Sails.IslandMesh as IslandMesh
import Sails.Physics as Physics
import Sails.Pirates as Pirates exposing (ShipKind(..))
import Sails.ShipMesh exposing (Muzzle)
import Sails.Structures as Structures exposing (Kind(..), Structure)
import Sails.Types exposing (Cannonball, Faction(..))
import Sails.World as World
import Sails.Wreck as Wreck
import Test exposing (Test, describe, test)


{-| A fresh voyage with no patrol ships about.
-}
fresh : SailModel
fresh =
    let
        m =
            Sail.initSail En Boats.default Archipelago.defaultCourse True Nothing { available = False, enabled = False } 800 600
    in
    { m | pirates = [] }


step : SailModel -> SailModel
step m =
    Tuple.first (Sail.update (Tick (1000 / 60)) m)


{-| Step until `done` holds, at most `n` frames.
-}
stepUntil : Int -> (SailModel -> Bool) -> SailModel -> SailModel
stepUntil n done m =
    if n <= 0 || done m then
        m

    else
        stepUntil (n - 1) done (step m)


firstOf : Kind -> SailModel -> Maybe Structure
firstOf kind m =
    m.structures.structures |> List.filter (\s -> s.kind == kind) |> List.head


{-| A ball of `slot` sitting in a structure (its aim point, where a lob
comes down 0.6 m over it), hardly moving.
-}
ballIn : Int -> Int -> Structure -> Cannonball
ballIn slot id s =
    { id = id, sourceSlot = slot, position = Vec3.add (Structures.aimPoint s) (vec3 0 0.6 0), velocity = vec3 0 0.1 0, age = 0 }


{-| Fire `n` of the boat's own balls into a structure, one frame each.
-}
shell : Int -> Int -> Structure -> SailModel -> SailModel
shell slot n s m =
    List.foldl (\i acc -> step { acc | cannonballs = [ ballIn slot (900 + i) s ] }) m (List.range 1 n)


hitsTaken : SailModel -> Structure -> Int
hitsTaken m s =
    Structures.durability s.kind - Structures.hitsLeft m.structures s


starboardGun : Muzzle
starboardGun =
    { position = vec3 1.2 1.1 0.4, side = 1, direction = vec3 1 0 0 }


dummyProp : BrickProps.PropModel
dummyProp =
    BrickProps.buildWith BrickProps.defaultDetailOptions "" Dict.empty


emptyBuild : Sail.BuiltPlot
emptyBuild =
    { doc = Document.parse "", ldraw = "", brickCount = 0 }


plotsOf : SailModel -> List PlotPlan
plotsOf m =
    List.concatMap .plots m.islandMeshes


{-| The standing player's building on a plot.
-}
builtOn : PlotPlan -> SailModel -> Maybe Structure
builtOn plot m =
    Structures.standing m.structures
        |> List.filter (\s -> Structures.builtPlotId s == Just plot.id)
        |> List.head


{-| Whether a plot's empty pad is in its island's dressing.
-}
padShown : PlotPlan -> SailModel -> Bool
padShown plot m =
    List.drop plot.island m.islandMeshes
        |> List.head
        |> Maybe.map (\e -> List.member (Dressing.plotItem plot) e.items && List.any (\p -> p.item == Dressing.plotItem plot) e.placed)
        |> Maybe.withDefault False


{-| Build on a plot, shoot the building down and build on the plot again.
-}
buildShootRebuild : PlotPlan -> SailModel -> Expect.Expectation
buildShootRebuild plot m0 =
    let
        built =
            Sail.applyBuiltPlot plot emptyBuild dummyProp m0
    in
    case builtOn plot built of
        Just b ->
            let
                razed =
                    shell 1 (Structures.durability BuiltPlot) b built

                rebuilt =
                    Sail.applyBuiltPlot plot emptyBuild dummyProp razed

                builtItems m =
                    List.drop plot.island m.islandMeshes
                        |> List.head
                        |> Maybe.map (.items >> List.filter (\it -> it.prop == "built:" ++ plot.id) >> List.length)
            in
            Expect.all
                [ \_ -> Expect.equal ( True, False, Just 1 ) ( Dict.member plot.id built.builtPlots, padShown plot built, builtItems built )
                , \_ -> Expect.equal ( False, True, Just 0 ) ( Dict.member plot.id razed.builtPlots, padShown plot razed, builtItems razed )
                , \_ -> Expect.equal ( True, [] ) ( List.member plot (plotsOf razed), List.filter (\r -> Vec3.getX r.at == plot.spot.x && Vec3.getZ r.at == plot.spot.z) (Structures.rubble razed.structures) )
                , \_ -> Expect.equal ( True, False, Just 1 ) ( Dict.member plot.id rebuilt.builtPlots, padShown plot rebuilt, builtItems rebuilt )
                , \_ -> Expect.notEqual Nothing (builtOn plot rebuilt)
                ]
                ()

        Nothing ->
            Expect.fail "no building on the plot"


suite : Test
suite =
    describe "Sails.Structures"
        [ describe "durability table"
            [ test "every kind takes at least one hit" <|
                \_ -> Expect.equal [] (List.filter (\k -> Structures.durability k < 1) Structures.kinds)
            , test "a harbour pier takes the hits it always took" <|
                \_ -> Expect.equal ( 4, 4 ) ( Harbours.hitsToDestroy, Structures.durability HarbourPier )
            , test "stone outlasts timber, the fort outlasts all" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.atLeast (Structures.durability Cottage + 1) (Structures.durability StoneHouse)
                        , \_ -> Expect.equal [ Fort ] (List.filter (\k -> List.all (\o -> Structures.durability o <= Structures.durability k) Structures.kinds) Structures.kinds)
                        ]
                        ()
            , test "dressing props map to their kinds, trees and rocks to none" <|
                \_ ->
                    Expect.equal
                        [ Just Cottage, Just StoneHouse, Just TownHall, Just TownHall, Just Fort, Just Lighthouse, Just Cairn, Just Barn, Just BuiltPlot, Nothing, Nothing, Nothing, Nothing ]
                        (List.map Structures.kindOfProp [ "dec:house:cottage", "dec:house:stoneHouse:snow", "dec:hall", "dec:hall:snow", "fort", "dec:lighthouse", "dec:cairn", "barn", "built:plot:0:0", "dec:plot", "rock", "dec:fence", "dec:lamp" ])
            ]
        , describe "the voyage's structures"
            [ test "the islands' buildings and one pier per town, each with its own id" <|
                \_ ->
                    let
                        all =
                            fresh.structures.structures
                    in
                    Expect.all
                        [ \_ -> Expect.equal (List.length fresh.course.towns) (List.length (List.filter (\s -> s.kind == TownPier) all))
                        , \_ -> Expect.atLeast (List.length fresh.course.towns) (List.length (List.filter (\s -> s.kind == Cottage) all))
                        , \_ -> Expect.equal (List.range 0 (List.length all - 1)) (List.map .id all)
                        , \_ -> Expect.equal True (List.all (\s -> Structures.contains s (Vec3.add (Structures.aimPoint s) (vec3 0 0.6 0))) all)
                        ]
                        ()
            , test "a ball well clear of a building misses it" <|
                \_ ->
                    case firstOf Cottage fresh of
                        Just s ->
                            Expect.equal False (Structures.contains s (vec3 s.x (s.base + s.height + 3) s.z) || Structures.contains s (vec3 (s.x + 12) (s.base + 1) s.z))

                        Nothing ->
                            Expect.fail "no dockhouse"
            ]
        , describe "damage and destruction"
            [ test "a hit counts and shows the structure's durability bar" <|
                \_ ->
                    case firstOf Cottage fresh of
                        Just s ->
                            let
                                after =
                                    shell 1 1 s fresh
                            in
                            Expect.all
                                [ \m -> Expect.equal 1 (hitsTaken m s)
                                , \m -> Expect.equal [ ( "structure:" ++ String.fromInt s.id, Structures.durability Cottage - 1, Structures.durability Cottage ) ] (List.map (\k -> ( k.key, k.left, k.total )) m.damageMarks)
                                , \m -> Expect.equal [] (List.filter (\b -> b.id > 900) m.cannonballs)
                                ]
                                after

                        Nothing ->
                            Expect.fail "no dockhouse"
            , test "at its durability a building falls: out of the dressing, an empty plot in its place" <|
                \_ ->
                    case firstOf Cottage fresh of
                        Just s ->
                            let
                                n =
                                    Structures.durability Cottage

                                almost =
                                    shell 1 (n - 1) s fresh

                                down =
                                    shell 1 1 s almost

                                islandOf m =
                                    Structures.islandsFor m.structures m.islandMeshes |> List.drop s.island |> List.head

                                stillDressed m =
                                    islandOf m |> Maybe.map (\e -> List.any (\p -> Just p.item == s.item) e.placed && List.any (\it -> Just it == s.item) e.items) |> Maybe.withDefault False
                            in
                            Expect.all
                                [ \_ -> Expect.equal False (Structures.isDestroyed almost.structures s)
                                , \_ -> Expect.equal True (stillDressed almost)
                                , \_ -> Expect.equal True (Structures.isDestroyed down.structures s)
                                , \_ -> Expect.equal False (stillDressed down)
                                , \_ -> Expect.equal 0 (List.length (Structures.rubble down.structures))
                                , \_ ->
                                    Expect.equal (Maybe.map (\pl -> [ pl.id ]) (Structures.ruinPlot s))
                                        (islandOf down |> Maybe.map (.plots >> List.map .id >> List.filter (String.startsWith "ruin:")))
                                , \_ -> Expect.equal False (List.member s (Structures.standing down.structures))
                                , \_ -> Expect.equal True (stillDressed fresh)
                                ]
                                ()

                        Nothing ->
                            Expect.fail "no town hall"
            , test "falls split an island's far look once and drop each fallen building's piece" <|
                \_ ->
                    let
                        pairOnOneIsland =
                            fresh.structures.structures
                                |> List.filter (\b -> Structures.isBuilding b.kind && b.item /= Nothing && not (Maybe.withDefault True (Maybe.map .small b.item)))
                                |> (\bs -> List.filterMap (\a -> List.filter (\b -> b.island == a.island && b.id /= a.id) bs |> List.head |> Maybe.map (Tuple.pair a)) bs)
                                |> List.head
                    in
                    case pairOnOneIsland of
                        Just ( a, b ) ->
                            let
                                one =
                                    shell 1 (Structures.durability a.kind) a fresh

                                two =
                                    shell 1 (Structures.durability b.kind) b one

                                original =
                                    List.drop a.island fresh.islandMeshes |> List.head

                                islandOf m =
                                    Structures.islandsFor m.structures m.islandMeshes |> List.drop a.island |> List.head

                                gone =
                                    List.filterMap .item [ a, b ]

                                keep it =
                                    not (List.member it gone)

                                standingPieces =
                                    original
                                        |> Maybe.map (\e -> List.filter (\it -> keep it && not it.small && Structures.kindOfProp it.prop /= Nothing) e.items)
                                        |> Maybe.withDefault []

                                pieceItems m =
                                    islandOf m |> Maybe.andThen .farPieces |> Maybe.map (\p -> List.map Tuple.first p.pieces)

                                -- The empty pads the fallen houses leave
                                -- (none for a landmark, which leaves rubble).
                                pads =
                                    List.filterMap Structures.ruinPlot [ a, b ] |> List.map Dressing.plotItem

                                rubbleKinds =
                                    List.filter (\x -> Structures.ruinPlot x == Nothing) [ a, b ]
                            in
                            Expect.all
                                [ \_ -> Expect.equal 1 one.structures.farBakes
                                , \_ -> Expect.equal 1 two.structures.farBakes
                                , \_ -> Expect.equal (Just standingPieces) (pieceItems two)
                                , \_ -> Expect.equal (Maybe.map (\e -> List.filter keep e.items ++ pads) original) (Maybe.map .items (islandOf two))
                                , \_ -> Expect.equal (Maybe.map (\e -> List.filter (\p -> keep p.item) e.placed |> List.map .item) original |> Maybe.map (\items -> items ++ pads)) (Maybe.map (.placed >> List.map .item) (islandOf two))
                                , \_ -> Expect.equal (Maybe.map (\e -> List.filter (\p -> keep p.item) e.landmarks |> List.map .item) original) (Maybe.map (.landmarks >> List.map .item) (islandOf two))
                                , \_ -> Expect.equal (List.length rubbleKinds) (List.length (Structures.rubble two.structures))
                                ]
                                ()

                        Nothing ->
                            Expect.fail "no two buildings on one island"
            , test "with nothing fallen no far look is split" <|
                \_ ->
                    let
                        later =
                            List.foldl (\_ m -> step m) fresh (List.range 1 5)
                    in
                    Expect.all
                        [ \m -> Expect.equal 0 m.structures.farBakes
                        , \m -> Expect.equal [] (List.filterMap .farPieces (Structures.islandsFor m.structures m.islandMeshes))
                        ]
                        later
            , test "a fallen building takes no more hits: balls fly on through" <|
                \_ ->
                    case firstOf Cottage fresh of
                        Just s ->
                            let
                                down =
                                    shell 1 (Structures.durability Cottage) s fresh

                                again =
                                    step { down | cannonballs = [ ballIn 1 990 s ] }
                            in
                            Expect.all
                                [ \m -> Expect.equal (Structures.durability Cottage) (hitsTaken m s)
                                , \m -> Expect.equal 1 (List.length (List.filter (\b -> b.id == 990) m.cannonballs))
                                ]
                                again

                        Nothing ->
                            Expect.fail "no cottage"
            , test "a town pier shot down bursts into bricks and is no longer drawn" <|
                \_ ->
                    case firstOf TownPier fresh of
                        Just s ->
                            let
                                down =
                                    shell 1 (Structures.durability TownPier) s fresh
                            in
                            Expect.all
                                [ \m -> Expect.equal (List.filterMap identity [ s.town ]) (Structures.townPiersDown m.structures)
                                , \m -> Expect.atLeast Wreck.pieceCount (List.length m.debris)
                                ]
                                down

                        Nothing ->
                            Expect.fail "no town pier"
            , test "the patrol ships' balls hit buildings but not piers" <|
                \_ ->
                    case ( firstOf Cottage fresh, firstOf TownPier fresh ) of
                        ( Just cottage, Just pier ) ->
                            let
                                after =
                                    step { fresh | cannonballs = [ ballIn (Pirates.shipSlot 0) 901 cottage, ballIn (Pirates.shipSlot 0) 902 pier ] }
                            in
                            Expect.equal ( 1, 0 ) ( hitsTaken after cottage, hitsTaken after pier )

                        _ ->
                            Expect.fail "no cottage or pier"
            , test "sailing the course again stands everything up again" <|
                \_ ->
                    case firstOf Cottage fresh of
                        Just s ->
                            let
                                restarted =
                                    Tuple.first (Sail.update RestartCourse (shell 1 (Structures.durability Cottage) s fresh))
                            in
                            Expect.equal ( Dict.empty, [] ) ( restarted.structures.damage, restarted.structures.fallen )

                        Nothing ->
                            Expect.fail "no cottage"
            ]
        , describe "choosing a target"
            [ test "ships in range come first" <|
                \_ ->
                    let
                        foe =
                            vec3 20 0 0

                        house =
                            vec3 8 4 0
                    in
                    Expect.equal [ foe ] (Structures.cannonTargets (vec3 0 0 0) [ foe ] [ house ])
            , test "with no ship in range, the structures in range join the foes" <|
                \_ ->
                    let
                        farFoe =
                            vec3 80 0 0

                        near =
                            vec3 12 4 0

                        tooFar =
                            vec3 0 4 (Physics.cannonRange + 5)
                    in
                    Expect.equal [ farFoe, near ] (Structures.cannonTargets (vec3 0 0 0) [ farFoe ] [ near, tooFar ])
            , test "the harbour the boat docks at next is never a target" <|
                \_ ->
                    Expect.equal [ vec3 5 0 6 ] (Structures.pierAims (Just 0) [ ( 0, { x = 1, z = 2 } ), ( 1, { x = 5, z = 6 } ) ])
            , test "a patrol ship fires at the boat in reach, else the nearest building in reach" <|
                \_ ->
                    let
                        ship =
                            vec3 0 0 0

                        a =
                            vec3 10 5 0

                        b =
                            vec3 0 5 6

                        out =
                            vec3 0 5 (Pirates.reach + 3)
                    in
                    Expect.equal
                        [ Just (vec3 15 0 0), Just b, Nothing ]
                        [ Structures.npcTarget Pirates.reach ship (vec3 15 0 0) [ a, b ]
                        , Structures.npcTarget Pirates.reach ship (vec3 90 0 0) [ a, b, out ]
                        , Structures.npcTarget Pirates.reach ship (vec3 90 0 0) [ out ]
                        ]
            , test "a ship never shells its own side or a town with no flag" <|
                \_ ->
                    Expect.equal [] (List.filter (\s -> s.faction == Just Pirates || s.faction == Nothing) (Structures.rivalBuildings Pirates fresh.structures))
            , test "a built cannon lobs onto a target high over its muzzle" <|
                \_ ->
                    let
                        state =
                            let
                                s =
                                    Physics.initSailingState fresh.course
                            in
                            { s | position = vec3 0 0 0, heading = 0, speed = 0 }

                        muzzle =
                            Physics.muzzleWorld state starboardGun

                        target =
                            Vec3.add muzzle (vec3 18 5 0)

                        v =
                            Vec3.toRecord (Physics.cannonShotVelocity state starboardGun (Just (Vec3.sub target (vec3 0 0.6 0))))

                        t =
                            18 / v.x

                        rise =
                            v.y * t - 0.5 * 9.81 * t * t
                    in
                    Expect.within (Expect.Absolute 0.05) 5 rise
            , test "with no ship about, the F key's cannon shot comes down on the nearest building" <|
                \_ ->
                    let
                        -- Every pier down, so the nearest target is a building.
                        piersDown =
                            fresh.structures.structures
                                |> List.filter (\s -> s.kind == TownPier)
                                |> List.foldl (\s d -> Dict.insert s.id (Structures.durability TownPier) d) Dict.empty

                        cleared =
                            let
                                st =
                                    fresh.structures
                            in
                            { fresh
                                | structures = { st | damage = piersDown }
                                , harbourDamage = List.foldl (\( i, _ ) d -> Harbours.wreck i d) Dict.empty (Harbours.footprints fresh.course)
                            }
                    in
                    case firstOf Cottage cleared of
                        Just cottage ->
                            let
                                isl =
                                    List.drop cottage.island cleared.course.islands |> List.head |> Maybe.withDefault { x = 0, z = 0, radius = 1, height = 1, role = Sails.Types.Hub }

                                bearing =
                                    atan2 (cottage.x - isl.x) (cottage.z - isl.z)

                                at =
                                    vec3 (isl.x + sin bearing * (isl.radius + 3)) 0 (isl.z + cos bearing * (isl.radius + 3))

                                nearest =
                                    Structures.standing cleared.structures
                                        |> List.sortBy (\s -> Physics.horizontalDistance at (Structures.aimPoint s))
                                        |> List.head
                                        |> Maybe.withDefault cottage

                                aim =
                                    Vec3.toRecord (Vec3.sub (Structures.aimPoint nearest) at)

                                heading =
                                    atan2 (negate aim.z) aim.x * 180 / pi

                                st0 =
                                    cleared.state

                                ready =
                                    { cleared
                                        | state = { st0 | position = at, heading = heading, speed = 0 }
                                        , cannons = [ starboardGun ]
                                        , anchored = True
                                        , sailLevel = 0
                                    }

                                fired =
                                    Tuple.first (Sail.update FireCannons ready)

                                landed =
                                    stepUntil 150 (\m -> hitsTaken m nearest > 0) fired
                            in
                            Expect.all
                                [ \_ -> Expect.equal True (Structures.isBuilding nearest.kind)
                                , \_ -> Expect.atMost Physics.cannonRange (Physics.horizontalDistance at (Structures.aimPoint nearest))
                                , \_ -> Expect.equal 1 (List.length fired.cannonballs)
                                , \_ -> Expect.equal 1 (hitsTaken landed nearest)
                                ]
                                ()

                        Nothing ->
                            Expect.fail "no town hall"
            , test "a patrol ship with the boat far off shells a rival building in its reach" <|
                \_ ->
                    case Structures.rivalBuildings Pirates fresh.structures |> List.head of
                        Just target ->
                            let
                                pirate =
                                    { id = 0, centreX = target.x + 12, centreZ = target.z, radius = 0.01, lapSeconds = 10000, phase = 0, direction = 1, faction = Pirates, kind = Sloop }

                                st0 =
                                    fresh.state

                                far =
                                    { fresh | pirates = [ pirate ], state = { st0 | position = vec3 (target.x + 300) 0 target.z } }

                                -- The ball may come down on a house of the same
                                -- town on its way in: any of the rival town's.
                                rivals =
                                    List.filter (\s -> s.faction == target.faction) (Structures.rivalBuildings Pirates fresh.structures)

                                shelled m =
                                    List.filter (\s -> hitsTaken m s > 0) fresh.structures.structures

                                after =
                                    stepUntil 240 (\m -> not (List.isEmpty (shelled m))) far
                            in
                            Expect.all
                                [ \m -> Expect.equal 1 (List.length (shelled m))
                                , \m -> Expect.equal True (List.all (\s -> List.member s rivals) (shelled m))
                                ]
                                after

                        Nothing ->
                            Expect.fail "no rival building"
            ]
        , describe "player-built plots and the plots fallen buildings leave"
            [ test "applyBuiltPlot, removePlotMarker, restorePlotMarker, and registerBuiltPlot work and collapse" <|
                \_ ->
                    let
                        maybeFirstPlot =
                            fresh.islandMeshes
                                |> List.indexedMap (\i e -> List.head e.plots |> Maybe.map (Tuple.pair i))
                                |> List.filterMap identity
                                |> List.head
                    in
                    case maybeFirstPlot of
                        Just ( islIdx, plot ) ->
                            let
                                entry0 =
                                    List.drop islIdx fresh.islandMeshes |> List.head

                                removed =
                                    Maybe.map (IslandMesh.removePlotMarker plot.id) entry0

                                restored =
                                    Maybe.map (IslandMesh.restorePlotMarker plot.id) removed

                                applied =
                                    Maybe.map (IslandMesh.applyBuiltPlot plot.id dummyProp) entry0

                                updatedMeshes =
                                    List.indexedMap
                                        (\i e ->
                                            if i == islIdx then
                                                IslandMesh.applyBuiltPlot plot.id dummyProp e

                                            else
                                                e
                                        )
                                        fresh.islandMeshes

                                st1 =
                                    Structures.registerBuiltPlot islIdx plot dummyProp fresh.structures

                                modelWithPlot =
                                    { fresh | islandMeshes = updatedMeshes, structures = st1 }
                            in
                            case firstOf BuiltPlot modelWithPlot of
                                Just builtStruct ->
                                    let
                                        down =
                                            shell 1 (Structures.durability BuiltPlot) builtStruct modelWithPlot

                                        islAfter =
                                            Structures.islandsFor down.structures down.islandMeshes |> List.drop islIdx |> List.head
                                    in
                                    Expect.all
                                        [ \_ -> Expect.equal (Just False) (Maybe.map (\e -> List.any (\it -> it.prop == "dec:plot" && it.spot == plot.spot) e.items) removed)
                                        , \_ -> Expect.equal (Just True) (Maybe.map (\e -> List.any (\it -> it.prop == "dec:plot" && it.spot == plot.spot) e.items) restored)
                                        , \_ -> Expect.equal (Just True) (Maybe.map (\e -> List.any (\p -> p.item.prop == "built:" ++ plot.id && p.customProp /= Nothing) e.placed) applied)
                                        , \_ -> Expect.equal True (Structures.isDestroyed down.structures builtStruct)
                                        , \_ -> Expect.equal (Just False) (Maybe.map (\e -> List.any (\it -> it.prop == "built:" ++ plot.id) e.items) islAfter)
                                        ]
                                        ()

                                Nothing ->
                                    Expect.fail "no BuiltPlot structure registered"

                        Nothing ->
                            Expect.fail "no plot on any island"
            , test "a fallen cottage leaves an empty 4 x 4 plot on its spot, its id from the island and the building" <|
                \_ ->
                    case firstOf Cottage fresh of
                        Just s ->
                            let
                                down =
                                    shell 1 (Structures.durability Cottage) s fresh

                                plot =
                                    Structures.ruinPlot s
                            in
                            Expect.all
                                [ \_ -> Expect.equal (Just ( "ruin:" ++ String.fromInt s.island ++ ":" ++ String.fromInt s.id, ( 4, 4 ), s.island )) (Maybe.map (\p -> ( p.id, ( p.widthStuds, p.depthStuds ), p.island )) plot)
                                , \_ -> Expect.equal (Maybe.map .spot s.item) (Maybe.map .spot plot)
                                , \_ -> Expect.equal (Just ( False, True )) (Maybe.map (\p -> ( List.member p (plotsOf fresh), List.member p (plotsOf down) )) plot)
                                , \_ -> Expect.equal (Just ( False, True )) (Maybe.map (\p -> ( padShown p fresh, padShown p down )) plot)
                                , \_ -> Expect.equal (Just "dec:plot:4x4") (Maybe.map (Dressing.plotItem >> .prop) plot)
                                , \_ -> Expect.equal [] (Structures.rubble down.structures)
                                ]
                                ()

                        Nothing ->
                            Expect.fail "no cottage"
            , test "the hub's landmark leaves rubble, no plot" <|
                \_ ->
                    case List.filter (\x -> List.member x.kind [ Fort, Lighthouse, Cairn ]) fresh.structures.structures of
                        s :: _ ->
                            let
                                down =
                                    shell 1 (Structures.durability s.kind) s fresh
                            in
                            Expect.equal ( Nothing, 1, plotsOf fresh ) ( Structures.ruinPlot s, List.length (Structures.rubble down.structures), plotsOf down )

                        [] ->
                            Expect.fail "no landmark"
            , test "a building on a fallen cottage's plot, shot down, leaves the plot empty and unbuilt, to be built on again" <|
                \_ ->
                    case firstOf Cottage fresh |> Maybe.andThen (\s -> Structures.ruinPlot s |> Maybe.map (Tuple.pair s)) of
                        Just ( s, plot ) ->
                            buildShootRebuild plot (shell 1 (Structures.durability Cottage) s fresh)

                        Nothing ->
                            Expect.fail "no cottage"
            , test "a building on an island's own plot, shot down, leaves the plot empty and unbuilt, to be built on again" <|
                \_ ->
                    case plotsOf fresh of
                        plot :: _ ->
                            buildShootRebuild plot fresh

                        [] ->
                            Expect.fail "no plot"
            , test "a saved voyage with a building on a fallen cottage's plot resumes with the cottage down and the plot built" <|
                \_ ->
                    case firstOf Cottage fresh |> Maybe.andThen (\s -> Structures.ruinPlot s |> Maybe.map (Tuple.pair s)) of
                        Just ( s, plot ) ->
                            let
                                built =
                                    Sail.applyBuiltPlot plot emptyBuild dummyProp (shell 1 (Structures.durability Cottage) s fresh)

                                resumed =
                                    Sail.captureSnapshot built |> Maybe.map (\snap -> Sail.restoreSnapshot snap fresh)
                            in
                            Expect.equal (Just ( [ plot.id ], True, True ))
                                (Maybe.map (\m -> ( Dict.keys m.builtPlots, List.member plot (plotsOf m), Structures.isDestroyed m.structures s )) resumed)

                        Nothing ->
                            Expect.fail "no cottage"
            , test "a building shot down is not saved with the voyage" <|
                \_ ->
                    case plotsOf fresh of
                        plot :: _ ->
                            let
                                built =
                                    Sail.applyBuiltPlot plot emptyBuild dummyProp fresh

                                razed =
                                    builtOn plot built
                                        |> Maybe.map (\b -> shell 1 (Structures.durability BuiltPlot) b built)
                            in
                            Expect.equal ( Just [ plot.id ], Just [] )
                                ( Sail.captureSnapshot built |> Maybe.map (.builtPlots >> List.map .plotId)
                                , razed |> Maybe.andThen Sail.captureSnapshot |> Maybe.map (.builtPlots >> List.map .plotId)
                                )

                        [] ->
                            Expect.fail "no plot"
            , describe "IslandMesh LOD hysteresis and staggering"
                [ test "ensureNearShells staggers distant far builds to 2 per frame, defers/evicts bareShell, and evicts studs beyond 105 m" <|
                    \_ ->
                        let
                            palette =
                                World.islandPalette fresh.course.map

                            meshes0 =
                                fresh.islandMeshes

                            eyeFar =
                                vec3 10000 10 10000

                            meshes1 =
                                IslandMesh.ensureNearShells palette 80 eyeFar meshes0

                            meshes2 =
                                IslandMesh.ensureNearShells palette 80 eyeFar meshes1

                            builtFarCount ms =
                                List.length (List.filter (\e -> e.far /= Nothing) ms)

                            builtBareCount ms =
                                List.length (List.filter (\e -> e.bareShell /= Nothing) ms)
                        in
                        case meshes0 of
                            entry0 :: _ ->
                                let
                                    isl0 =
                                        entry0.island

                                    eyeAt dist =
                                        vec3 (isl0.x + isl0.radius + dist) 10 isl0.z

                                    mNear =
                                        IslandMesh.ensureNearShells palette 80 (eyeAt 50) meshes0

                                    mHyst =
                                        IslandMesh.ensureNearShells palette 80 (eyeAt 95) mNear

                                    mEvict =
                                        IslandMesh.ensureNearShells palette 80 (eyeAt 110) mHyst

                                    mBareHyst =
                                        IslandMesh.ensureNearShells palette 80 (eyeAt 135) mNear

                                    mBareEvict =
                                        IslandMesh.ensureNearShells palette 80 (eyeAt 150) mBareHyst

                                    hasStuds ms =
                                        List.head ms |> Maybe.andThen .studs |> (/=) Nothing

                                    hasBare ms =
                                        List.head ms |> Maybe.andThen .bareShell |> (/=) Nothing
                                in
                                Expect.all
                                    [ \_ -> Expect.equal (min 2 (List.length meshes0)) (builtFarCount meshes1)
                                    , \_ -> Expect.equal (min 4 (List.length meshes0)) (builtFarCount meshes2)
                                    , \_ -> Expect.equal 0 (builtBareCount meshes1)
                                    , \_ -> Expect.equal True (hasBare mNear)
                                    , \_ -> Expect.equal True (hasBare mBareHyst)
                                    , \_ -> Expect.equal False (hasBare mBareEvict)
                                    , \_ -> Expect.equal True (hasStuds mNear)
                                    , \_ -> Expect.equal True (hasStuds mHyst)
                                    , \_ -> Expect.equal False (hasStuds mEvict)
                                    ]
                                    ()

                            [] ->
                                Expect.fail "expected non-empty islandMeshes"
                , test "ensureNearShells supports 55 m desktop and 0 m mobile stud ranges with 25 m hysteresis" <|
                    \_ ->
                        let
                            palette =
                                World.islandPalette fresh.course.map

                            meshes0 =
                                fresh.islandMeshes

                            hasStuds ms =
                                List.head ms |> Maybe.andThen .studs |> (/=) Nothing
                        in
                        case meshes0 of
                            entry0 :: _ ->
                                let
                                    isl0 =
                                        entry0.island

                                    eyeAt dist =
                                        vec3 (isl0.x + isl0.radius + dist) 10 isl0.z

                                    dNear =
                                        IslandMesh.ensureNearShells palette 55 (eyeAt 45) meshes0

                                    dHyst =
                                        IslandMesh.ensureNearShells palette 55 (eyeAt 70) dNear

                                    dEvict =
                                        IslandMesh.ensureNearShells palette 55 (eyeAt 85) dHyst

                                    mMobile =
                                        IslandMesh.ensureNearShells palette 0 (eyeAt -5) meshes0
                                in
                                Expect.all
                                    [ \_ -> Expect.equal True (hasStuds dNear)
                                    , \_ -> Expect.equal True (hasStuds dHyst)
                                    , \_ -> Expect.equal False (hasStuds dEvict)
                                    , \_ -> Expect.equal False (hasStuds mMobile)
                                    ]
                                    ()

                            [] ->
                                Expect.fail "expected non-empty islandMeshes"
                , test "each island precomputes placed dressing items and unique propNames for direct PropModel rendering" <|
                    \_ ->
                        case fresh.islandMeshes of
                            entry0 :: _ ->
                                Expect.all
                                    [ \_ -> Expect.greaterThan 0 (List.length entry0.placed)
                                    , \_ -> Expect.greaterThan 0 (List.length entry0.propNames)
                                    ]
                                    ()

                            [] ->
                                Expect.fail "expected non-empty islandMeshes"
                ]
            , describe "Town pier and sea arch collisions"
                [ test "standingTownPiers collides with slow ships via Harbours.collide" <|
                    \_ ->
                        case Structures.standingTownPiers fresh.structures of
                            ( _, fp ) :: _ ->
                                let
                                    baseShip =
                                        Physics.initSailingState Archipelago.defaultCourse

                                    ship =
                                        { baseShip | position = vec3 fp.x 0 fp.z, heading = 0, speed = 1.0 }

                                    ( after, rammed ) =
                                        Harbours.collide (Structures.standingTownPiers fresh.structures) ship
                                in
                                Expect.all
                                    [ \_ -> Expect.equal True after.bumped
                                    , \_ -> Expect.equal 0 after.speed
                                    , \_ -> Expect.equal [] rammed
                                    ]
                                    ()

                            [] ->
                                Expect.fail "expected at least one standing town pier"
                , test "SeaArch stone pillars push boats out and report decorImpact" <|
                    \_ ->
                        let
                            baseCourse =
                                Archipelago.defaultCourse

                            archCourse =
                                { baseCourse | decor = [ { kind = Sails.Types.SeaArch, x = 100, z = 100, yaw = 0 } ] }

                            pillars =
                                Physics.solidDecorOf archCourse

                            baseShip =
                                Physics.initSailingState archCourse

                            before =
                                { baseShip | position = vec3 97.2 0 96.5, heading = 0, speed = 6.0 }

                            inside =
                                { baseShip | position = vec3 97.2 0 99.0, heading = 0, speed = 6.0 }

                            after =
                                Physics.collideDecor pillars inside

                            impact =
                                Physics.decorImpact pillars before after
                        in
                        Expect.all
                            [ \_ -> Expect.equal 2 (List.length pillars)
                            , \_ -> Expect.equal True after.bumped
                            , \_ -> Expect.lessThan 6.0 after.speed
                            , \_ -> Expect.notEqual Nothing impact
                            ]
                            ()
                ]
            ]
        ]
