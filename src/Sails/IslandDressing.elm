module Sails.IslandDressing exposing
    ( IslandPlan, Item, Spot, Obstacle(..)
    , plans, planIsland, treeCap, grassBand, treeSpacing, isClear, smallPropRange
    , propParity, landmarkSpot
    )

{-| What stands on each island: its trees, towns, farm, rocks, undergrowth
and landmark, as a list of brick props (`Sails.IslandDecor`) with where each
stands (`Item`).

Placement (`planIsland`) is a pure function of the archipelago and the
island's index, seeded by the map code, so every seat of a room sees the
same islands (it looks at the docks of every route, not one seat's):

  - each town (`Sails.Types.Town`) gets a cluster round its square: the town
    hall facing the sea, a tavern with barrels and then three to five more
    houses of the six `Sails.IslandDecor.HouseStyle`s either side, in two
    rows facing a path where the grass is wide enough and one row facing the
    sea where it is not; every house lays the path in front of its door, and
    a spur of tiles runs from the square to the town's pier;
  - the trees grow in two or three seeded groves in the grass band
    (`grassBand`), Poisson style (darts kept at least `treeSpacing`, 3 m,
    apart), then a few loose trees, up to `treeCap` per island role, of the
    biome's kinds (`Sails.IslandDecor.treeKinds`) in the season's leaves;
  - they keep clear (`isClear`) of the town bearing (30 degrees either side),
    every building and the path, every dock of every route on the island
    and its pier corridor, the treasure and the hub's landmark;
  - bushes, flowers and street lamps are small props, drawn only within
    `smallPropRange` of the camera.

`Sails.IslandMesh` plans every island once per voyage and merges the far
look of the props into one mesh per island; `Sails.Render` draws the real
bricks of the islands near the camera.

@docs IslandPlan, Item, Spot, Obstacle
@docs plans, planIsland, treeCap, grassBand, treeSpacing, isClear, smallPropRange
@docs propParity, landmarkSpot

-}

import Game.MapParams as MapParams exposing (Biome(..), MapParams)
import Random
import Sails.Archipelago exposing (Archipelago)
import Sails.IslandDecor as Decor exposing (HouseStyle(..), Look, TreeKind(..))
import Sails.IslandGrid as IslandGrid exposing (Grid)
import Sails.IslandTemplates as IslandTemplates
import Sails.Scenery as Scenery
import Sails.Types exposing (Island, IslandRole(..), Town)
import Sails.World as World exposing (HubLandmark(..))
import Set exposing (Set)



-- TYPES


{-| A spot on an island: world metres (`x`, `z` on the sea plane and `y`
up) and the compass bearing its front faces.
-}
type alias Spot =
    { x : Float
    , y : Float
    , z : Float
    , bearing : Float
    }


{-| One brick prop on an island: its prop name (`Sails.IslandDecor`), where
it stands, the LDraw colour its colour-16 parts are painted, whether it is a
small prop, and the radius and height of its bounds in metres.
-}
type alias Item =
    { prop : String
    , spot : Spot
    , tint : Int
    , small : Bool
    , reach : Float
    , height : Float
    }


{-| What trees keep clear of: a disc round a point, the compass `Sector` of
a bearing from the island's centre (`half` degrees either side), or a
`Corridor` along a bearing from `from` metres out to the shore, `half`
metres either side of the ray.
-}
type Obstacle
    = Disc { x : Float, z : Float, r : Float }
    | Sector { bearing : Float, half : Float }
    | Corridor { bearing : Float, half : Float, from : Float }


{-| One island's dressing: the trees (also among the items), the obstacles
they kept clear of, and every item.
-}
type alias IslandPlan =
    { index : Int
    , island : Island
    , trees : List ( Spot, TreeKind )
    , obstacles : List Obstacle
    , items : List Item
    }



-- RULES


{-| The most trees an island of a role carries.
-}
treeCap : IslandRole -> Int
treeCap role =
    case role of
        Hub ->
            30

        HarbourIsle ->
            25

        TreasureIsle ->
            8

        Skerry ->
            2


{-| How thickly a biome is wooded, as a share of the cap.
-}
density : Biome -> Float
density biome =
    case biome of
        Farmland ->
            1

        Boreal ->
            1

        Desert ->
            0.6

        Fell ->
            0.45


{-| Least distance between two trees, in metres.
-}
treeSpacing : Float
treeSpacing =
    3


{-| Small props (bushes, flowers, street lamps) are drawn only this near the
camera, in metres.
-}
smallPropRange : Float
smallPropRange =
    80


{-| The flat grass ring of an island, from and to (metres from its centre),
inside the stepped shell of `Sails.IslandMesh`: outside the hill's foot and
inside the cliff top.
-}
grassBand : Island -> ( Float, Float )
grassBand isl =
    let
        ( a, b ) =
            case isl.role of
                Hub ->
                    ( 0.44, 0.78 )

                HarbourIsle ->
                    ( 0.4, 0.78 )

                TreasureIsle ->
                    ( 0.42, 0.78 )

                Skerry ->
                    ( 0.42, 0.58 )
    in
    ( a * isl.radius, b * isl.radius )


{-| Whether a point (world x, z) on an island keeps clear of every obstacle.
-}
isClear : Island -> List Obstacle -> ( Float, Float ) -> Bool
isClear isl obstacles ( x, z ) =
    let
        dx =
            x - isl.x

        dz =
            z - isl.z

        bearing =
            180 / pi * atan2 dx dz

        blocks o =
            case o of
                Disc d ->
                    (x - d.x) ^ 2 + (z - d.z) ^ 2 < d.r * d.r

                Sector s ->
                    angleApart bearing s.bearing < s.half

                Corridor c ->
                    let
                        along =
                            dx * sin (degrees c.bearing) + dz * cos (degrees c.bearing)

                        across =
                            abs (dx * cos (degrees c.bearing) - dz * sin (degrees c.bearing))
                    in
                    along > c.from && across < c.half
    in
    not (List.any blocks obstacles)


angleApart : Float -> Float -> Float
angleApart a b =
    abs (a - b - 360 * toFloat (floor ((a - b + 180) / 360)))



-- PLANNING


{-| The dressing of every island of an archipelago, in `islands` order.
-}
plans : Archipelago -> List IslandPlan
plans arch =
    List.indexedMap (planIsland arch) arch.islands


{-| Point on an island `r` metres out along compass `bearing`.
-}
polar : Island -> Float -> Float -> ( Float, Float )
polar isl bearing r =
    ( isl.x + r * sin (degrees bearing), isl.z + r * cos (degrees bearing) )


bearingOf : Island -> ( Float, Float ) -> Float
bearingOf isl ( x, z ) =
    180 / pi * atan2 (x - isl.x) (z - isl.z)


radiusOf : Island -> ( Float, Float ) -> Float
radiusOf isl ( x, z ) =
    sqrt ((x - isl.x) ^ 2 + (z - isl.z) ^ 2)


item : String -> Int -> Float -> Float -> Spot -> Item
item prop tint reach height spot =
    { prop = prop, spot = spot, tint = tint, small = False, reach = reach, height = height }


smallItem : String -> Int -> Spot -> Item
smallItem prop tint spot =
    { prop = prop, spot = spot, tint = tint, small = True, reach = 1.5, height = 1.2 }


{-| The dressing of the island at `index` in `arch.islands`.
-}
planIsland : Archipelago -> Int -> Island -> IslandPlan
planIsland arch index isl =
    let
        map =
            arch.map

        look =
            Decor.lookFor map

        dress =
            World.dressing map

        seed0 =
            Random.initialSeed (MapParams.streamSeed ("dressing/" ++ String.fromInt index) map)

        grid =
            IslandTemplates.gridFor isl
                |> IslandGrid.toBrickGrid isl

        -- Docks of every route on this island, and the hub's final harbour.
        docks =
            List.concatMap
                (\r ->
                    List.filterMap
                        (\( i, b ) ->
                            if i == isl then
                                Just b

                            else
                                Nothing
                        )
                        r.harbours
                        ++ (if isl == arch.hub then
                                [ r.finalBearing ]

                            else
                                []
                           )
                )
                arch.routes

        dockObstacles =
            List.concatMap
                (\b ->
                    [ Sector { bearing = b, half = 15 }
                    , Corridor { bearing = b, half = 3.5, from = 0.45 * isl.radius }
                    , Corridor { bearing = IslandGrid.snapBearing90 b, half = 3.5, from = 0.45 * isl.radius }
                    ]
                )
                docks

        dockLanes =
            List.concatMap
                (\b ->
                    [ Sector { bearing = b, half = 6 }
                    , Corridor { bearing = b, half = 2.8, from = 0.4 * isl.radius }
                    ]
                )
                docks

        treasureObstacles =
            arch.routes
                |> List.head
                |> Maybe.map
                    (\r ->
                        List.filterMap
                            (\( t, bearing ) ->
                                if t == isl then
                                    let
                                        ( tx, tz ) =
                                            polar isl bearing (0.86 * isl.radius)
                                    in
                                    Just (Disc { x = tx, z = tz, r = 4 })

                                else
                                    Nothing
                            )
                            r.treasures
                    )
                |> Maybe.withDefault []

        ( landmarkX, landmarkZ ) =
            ( isl.x + 0.2 * isl.radius, isl.z + 0.1 * isl.radius )

        landmarkObstacles =
            if isl.role == Hub then
                [ Disc { x = landmarkX, z = landmarkZ, r = 6 } ]

            else
                []

        fixedObstacles =
            dockObstacles ++ treasureObstacles ++ landmarkObstacles

        towns =
            List.filter (\t -> t.island == isl) arch.towns

        ( townParts, seed1 ) =
            List.foldl
                (\t ( acc, s ) ->
                    let
                        ( part, s2 ) =
                            -- Houses stand on the grass band, below the
                            -- landmark on the summit: only the docks' piers
                            -- (2.8 m either side) and the treasure limit them.
                            townCluster look isl grid (dockLanes ++ treasureObstacles) t s
                    in
                    ( acc ++ [ part ], s2 )
                )
                ( [], seed0 )
                towns

        townObstacles =
            List.concatMap .obstacles townParts

        ( farm, seed2 ) =
            if isl.role == HarbourIsle && dress.farm then
                farmOf isl grid (fixedObstacles ++ townObstacles) seed1

            else
                ( { items = [], obstacles = [] }, seed1 )

        obstacles =
            fixedObstacles ++ townObstacles ++ farm.obstacles

        ( trees, seed3 ) =
            placeTrees map isl grid obstacles seed2

        ( rocks, seed4 ) =
            if dress.rocks && isl.role /= Skerry && isl.role /= TreasureIsle then
                scatter isl obstacles (List.map Tuple.first trees) 3 seed3

            else
                ( [], seed3 )

        ( undergrowth, _ ) =
            placeUndergrowth look isl grid obstacles trees seed4

        treeItems =
            List.indexedMap
                (\k ( spot, kind ) ->
                    item (Decor.treeProp look.snow kind) (Decor.treeTint look (fract (0.618 * toFloat k + 0.17 * toFloat index)) kind) 3.6 6.5 spot
                )
                trees

        rockItems =
            List.filterMap
                (\( x, z ) ->
                    let
                        bearing =
                            IslandGrid.snapBearing90 (37 * x)
                    in
                    IslandGrid.snapToWorldStud (propParity "rock" bearing) isl grid ( x, z )
                        |> Maybe.andThen
                            (\s ->
                                if IslandGrid.isStuddedAtWorld isl grid ( s.x, s.z ) then
                                    Just (item "rock" 16 2 1.7 { x = s.x, z = s.z, y = s.y, bearing = bearing })

                                else
                                    Nothing
                            )
                )
                rocks

        landmark =
            if isl.role == Hub then
                let
                    spot =
                        landmarkSpot isl dress.landmark
                in
                case dress.landmark of
                    Fort ->
                        [ item "fort" 16 5 9.5 spot ]

                    Lighthouse ->
                        [ item "dec:lighthouse" 16 2 11.5 spot ]

                    Cairn ->
                        [ item "dec:cairn" 16 3.5 5 spot ]

            else
                []
    in
    { index = index
    , island = isl
    , trees = trees
    , obstacles = obstacles
    , items = landmark ++ List.concatMap .items townParts ++ farm.items ++ treeItems ++ rockItems ++ undergrowth
    }


fract : Float -> Float
fract v =
    v - toFloat (floor v)


type alias Gen a =
    Random.Generator a


{-| A seeded point in the grass band, even over its area.
-}
bandPoint : Island -> Gen ( Float, Float )
bandPoint isl =
    let
        ( rIn, rOut ) =
            grassBand isl
    in
    Random.map2
        (\a u ->
            polar isl a (sqrt (rIn * rIn + u * (rOut * rOut - rIn * rIn)))
        )
        (Random.float 0 360)
        (Random.float 0 1)


inBand : Island -> Float -> ( Float, Float ) -> Bool
inBand isl margin p =
    let
        ( rIn, rOut ) =
            grassBand isl

        r =
            radiusOf isl p
    in
    r >= rIn + margin && r <= rOut - margin


farFrom : Float -> List ( Float, Float ) -> ( Float, Float ) -> Bool
farFrom gap others ( x, z ) =
    List.all (\( ox, oz ) -> (x - ox) ^ 2 + (z - oz) ^ 2 >= gap * gap) others



-- TREES


{-| Whether a prop's base anti-studs are centred on even-stud seams (`True`,
for 2×2 / 4×4 / 6×4 / 8×6 models whose studs are at `±10, ±30, ...` LDU) or
odd-stud centres (`False`, for 1×1 / 3×3 models), in world X and Z after its
90°-snapped `bearing`.
-}
propParity : String -> Float -> { evenX : Bool, evenZ : Bool }
propParity prop bearing =
    if prop == "dec:tree:leafy" || prop == "dec:tree:birch" || prop == "dec:bush" || prop == "dec:lamp" then
        { evenX = False, evenZ = False }

    else if prop == "dec:fence" then
        if modBy 2 (round (bearing / 90)) == 1 then
            { evenX = False, evenZ = True }

        else
            { evenX = True, evenZ = False }

    else
        { evenX = True, evenZ = True }


snapSpotFor : String -> Island -> Grid -> Spot -> Spot
snapSpotFor prop isl grid s =
    let
        bearing =
            IslandGrid.snapBearing90 s.bearing
    in
    case IslandGrid.snapToWorldStud (propParity prop bearing) isl grid ( s.x, s.z ) of
        Just stud ->
            { x = stud.x
            , y = stud.y
            , z = stud.z
            , bearing = bearing
            }

        Nothing ->
            { x = s.x
            , y = IslandGrid.heightAt isl grid s.x s.z
            , z = s.z
            , bearing = bearing
            }


tryFindFlatSpot : String -> ( Float, Float ) -> Island -> Grid -> Spot -> Maybe Spot
tryFindFlatSpot =
    tryFindFlatSpotWith (always True)


tryFindFlatSpotWith : (Spot -> Bool) -> String -> ( Float, Float ) -> Island -> Grid -> Spot -> Maybe Spot
tryFindFlatSpotWith extraCheck prop halfSize isl grid s =
    let
        bearing =
            IslandGrid.snapBearing90 s.bearing

        parity =
            propParity prop bearing

        offsets =
            List.range -12 12
                |> List.concatMap (\dx -> List.map (\dz -> ( dx, dz )) (List.range -12 12))
                |> List.sortBy (\( dx, dz ) -> dx * dx + dz * dz)

        tryOffset ( dx, dz ) =
            let
                px =
                    s.x + toFloat dx * IslandGrid.studPitch

                pz =
                    s.z + toFloat dz * IslandGrid.studPitch
            in
            case IslandGrid.snapToWorldStud parity isl grid ( px, pz ) of
                Just stud ->
                    let
                        candidate =
                            { x = stud.x, y = stud.y, z = stud.z, bearing = bearing }
                    in
                    if IslandGrid.isFlatFootprint isl grid halfSize bearing ( stud.x, stud.z ) && extraCheck candidate then
                        Just candidate

                    else
                        Nothing

                Nothing ->
                    Nothing
    in
    offsets
        |> List.filterMap tryOffset
        |> List.head


findFlatSpot : String -> ( Float, Float ) -> Island -> Grid -> Spot -> Spot
findFlatSpot prop halfSize isl grid s =
    tryFindFlatSpot prop halfSize isl grid s
        |> Maybe.withDefault (snapSpotFor prop isl grid s)


{-| Where a hub island's landmark stands, snapped to an even-stud flat terrace
on its hill.
-}
landmarkSpot : Island -> HubLandmark -> Spot
landmarkSpot isl kind =
    let
        grid =
            IslandTemplates.gridFor isl
                |> IslandGrid.toBrickGrid isl

        ( prop, halfSize ) =
            case kind of
                Fort ->
                    ( "fort", ( 40 * Scenery.metersPerLdu, 40 * Scenery.metersPerLdu ) )

                Lighthouse ->
                    ( "dec:lighthouse", ( 20 * Scenery.metersPerLdu, 20 * Scenery.metersPerLdu ) )

                Cairn ->
                    ( "dec:cairn", ( 40 * Scenery.metersPerLdu, 20 * Scenery.metersPerLdu ) )
    in
    findFlatSpot prop halfSize isl grid { x = isl.x + 0.2 * isl.radius, z = isl.z + 0.1 * isl.radius, y = -0.6 + 0.94 * isl.height, bearing = 0 }


{-| Trees in two or three groves, then a few loose ones, kept `treeSpacing`
apart, in the band and clear of the obstacles, up to the role's cap. Every tree
is snapped to an occupied island stud (`IslandGrid.snapToStud`) with a 90°
orthogonal LEGO rotation.
-}
placeTrees : MapParams -> Island -> Grid -> List Obstacle -> Random.Seed -> ( List ( Spot, TreeKind ), Random.Seed )
placeTrees map isl grid obstacles seed0 =
    let
        cap =
            treeCap isl.role

        ( target, seed1 ) =
            case isl.role of
                Skerry ->
                    if isl.radius < 7 then
                        ( 0, seed0 )

                    else
                        Random.step (Random.int 0 cap) seed0

                TreasureIsle ->
                    let
                        roleCap =
                            if isl.radius < 10 then
                                min 5 cap

                            else
                                cap
                    in
                    ( min roleCap (round (toFloat roleCap * density map.biome)), seed0 )

                _ ->
                    ( min cap (round (toFloat cap * density map.biome)), seed0 )

        kinds =
            if isl.role == Skerry then
                Decor.skerryKinds map.biome

            else
                Decor.treeKinds map.biome

        ok placed p =
            inBand isl 1.2 p && isClear isl obstacles p && farFrom treeSpacing placed p

        ( groveCount, seed2 ) =
            Random.step (Random.int 2 3) seed1

        ( centreDraws, seed3 ) =
            Random.step (Random.list 30 (bandPoint isl)) seed2

        centres =
            List.foldl
                (\p acc ->
                    if List.length acc < groveCount && inBand isl 1.2 p && isClear isl obstacles p && farFrom 8 acc p then
                        acc ++ [ p ]

                    else
                        acc
                )
                []
                centreDraws

        ( rIn, rOut ) =
            grassBand isl

        groveR =
            clamp 3.5 8 (0.5 * (rOut - rIn) + 2)

        dartGen =
            Random.map3 (\g a u -> ( g, a, u )) (Random.int 0 2) (Random.float 0 360) (Random.float 0 1)

        ( darts, seed4 ) =
            Random.step (Random.list (24 * cap) dartGen) seed3

        groveTarget =
            round (0.8 * toFloat target)

        snapCandidate placed p =
            case IslandGrid.snapToWorldStud { evenX = True, evenZ = True } isl grid p of
                Just stud ->
                    let
                        q =
                            ( stud.x, stud.z )
                    in
                    if ok placed q && IslandGrid.isStuddedAtWorld isl grid q then
                        Just ( q, stud.y )

                    else
                        Nothing

                Nothing ->
                    Nothing

        grown =
            case centres of
                [] ->
                    []

                _ ->
                    List.foldl
                        (\( g, a, u ) acc ->
                            if List.length acc >= groveTarget then
                                acc

                            else
                                let
                                    ( cx, cz ) =
                                        List.drop (modBy (List.length centres) g) centres |> List.head |> Maybe.withDefault ( isl.x, isl.z )

                                    d =
                                        groveR * sqrt u

                                    p =
                                        ( cx + d * sin (degrees a), cz + d * cos (degrees a) )
                                in
                                case snapCandidate (List.map Tuple.first acc) p of
                                    Just hit ->
                                        acc ++ [ hit ]

                                    Nothing ->
                                        acc
                        )
                        []
                        darts

        ( loose, seed5 ) =
            Random.step (Random.list (12 * cap) (bandPoint isl)) seed4

        spots =
            List.foldl
                (\p acc ->
                    if List.length acc >= target then
                        acc

                    else
                        case snapCandidate (List.map Tuple.first acc) p of
                            Just hit ->
                                acc ++ [ hit ]

                            Nothing ->
                                acc
                )
                grown
                loose

        ( picks, seed6 ) =
            Random.step (Random.list (List.length spots) (Random.map2 Tuple.pair (Random.float 0 1) (Random.float 0 360))) seed5

        finalTrees =
            List.map2
                (\( ( x, z ), _ ) ( pick, yaw ) ->
                    let
                        kind =
                            weighted pick Pine kinds

                        bearing =
                            IslandGrid.snapBearing90 yaw

                        prop =
                            Decor.treeProp False kind
                    in
                    { prop = prop, bearing = bearing, kind = kind, x = x, z = z }
                )
                spots
                picks
                |> List.foldl
                    (\c ( acceptedPts, acc ) ->
                        case IslandGrid.snapToWorldStud (propParity c.prop c.bearing) isl grid ( c.x, c.z ) of
                            Just stud ->
                                let
                                    q =
                                        ( stud.x, stud.z )
                                in
                                if ok acceptedPts q && IslandGrid.isStuddedAtWorld isl grid q then
                                    ( q :: acceptedPts
                                    , ( { x = stud.x, y = stud.y, z = stud.z, bearing = c.bearing }, c.kind ) :: acc
                                    )

                                else
                                    ( acceptedPts, acc )

                            Nothing ->
                                ( acceptedPts, acc )
                    )
                    ( [], [] )
                |> Tuple.second
                |> List.reverse
    in
    ( finalTrees
    , seed6
    )


weighted : Float -> a -> List ( Float, a ) -> a
weighted pick default options =
    let
        total =
            List.sum (List.map Tuple.first options)

        go left opts =
            case opts of
                ( w, a ) :: rest ->
                    if left < w || List.isEmpty rest then
                        a

                    else
                        go (left - w) rest

                [] ->
                    default
    in
    go (pick * total) options


{-| `n` loose spots in the band clear of the obstacles and the trees.
-}
scatter : Island -> List Obstacle -> List Spot -> Int -> Random.Seed -> ( List ( Float, Float ), Random.Seed )
scatter isl obstacles trees n seed0 =
    let
        ( draws, seed1 ) =
            Random.step (Random.list (12 * n) (bandPoint isl)) seed0

        treePoints =
            List.map (\s -> ( s.x, s.z )) trees
    in
    ( List.foldl
        (\p acc ->
            if List.length acc < n && inBand isl 1.5 p && isClear isl obstacles p && farFrom 2.5 treePoints p && farFrom 4 acc p then
                acc ++ [ p ]

            else
                acc
        )
        []
        draws
    , seed1
    )


{-| Bushes under about a third of the trees and flowers at the grove edges
(not in autumn or winter).
-}
placeUndergrowth : Look -> Island -> Grid -> List Obstacle -> List ( Spot, TreeKind ) -> Random.Seed -> ( List Item, Random.Seed )
placeUndergrowth look isl grid obstacles trees seed0 =
    let
        gen =
            Random.map3 (\p a d -> { p = p, a = a, d = d }) (Random.float 0 1) (Random.float 0 360) (Random.float 1.4 2.0)

        ( draws, seed1 ) =
            Random.step (Random.list (List.length trees) gen) seed0

        treePoints =
            List.map (\( s, _ ) -> ( s.x, s.z )) trees

        one ( spot, _ ) r =
            let
                ( rx, rz ) =
                    ( spot.x + r.d * sin (degrees r.a), spot.z + r.d * cos (degrees r.a) )

                bearing =
                    IslandGrid.snapBearing90 r.a

                maybeChoice =
                    if r.p < 0.35 then
                        Just ( "dec:bush", look.bushes )

                    else if r.p < 0.5 && look.flowers then
                        Just ( "dec:flowers", 16 )

                    else
                        Nothing
            in
            maybeChoice
                |> Maybe.andThen
                    (\( prop, tint ) ->
                        IslandGrid.snapToWorldStud (propParity prop bearing) isl grid ( rx, rz )
                            |> Maybe.andThen
                                (\stud ->
                                    if inBand isl 0.8 ( stud.x, stud.z ) && isClear isl obstacles ( stud.x, stud.z ) && farFrom 1.2 treePoints ( stud.x, stud.z ) && IslandGrid.isStuddedAtWorld isl grid ( stud.x, stud.z ) then
                                        Just (smallItem prop tint { x = stud.x, y = stud.y, z = stud.z, bearing = bearing })

                                    else
                                        Nothing
                                )
                    )
    in
    ( List.filterMap identity (List.map2 one trees draws), seed1 )



-- TOWNS


type alias StudRect =
    { x0 : Int
    , x1 : Int
    , z0 : Int
    , z1 : Int
    }


rotateStudRect : Float -> StudRect -> StudRect
rotateStudRect bearing r =
    case modBy 4 (round (bearing / 90)) of
        1 ->
            { x0 = r.z0, x1 = r.z1, z0 = negate r.x1, z1 = negate r.x0 }

        2 ->
            { x0 = negate r.x1, x1 = negate r.x0, z0 = negate r.z1, z1 = negate r.z0 }

        3 ->
            { x0 = negate r.z1, x1 = negate r.z0, z0 = r.x0, z1 = r.x1 }

        _ ->
            r


rectStudCells : Island -> Spot -> StudRect -> List ( Int, Int )
rectStudCells isl spot rect =
    let
        cx =
            round ((spot.x - isl.x) / IslandGrid.studPitch)

        cz =
            round ((spot.z - isl.z) / IslandGrid.studPitch)

        r =
            rotateStudRect spot.bearing rect
    in
    List.range r.x0 (r.x1 - 1)
        |> List.concatMap (\ix -> List.map (\iz -> ( cx + ix, cz + iz )) (List.range r.z0 (r.z1 - 1)))


buildingStudCells : Island -> Int -> Int -> Spot -> List ( Int, Int )
buildingStudCells isl w d spot =
    let
        hw =
            w // 2

        hd =
            d // 2
    in
    rectStudCells isl spot { x0 = negate hw, x1 = hw, z0 = negate hd, z1 = hd }
        ++ rectStudCells isl spot { x0 = negate hw, x1 = hw, z0 = 3, z1 = 5 }


tileStudCells : Island -> Spot -> List ( Int, Int )
tileStudCells isl spot =
    rectStudCells isl spot { x0 = -2, x1 = 2, z0 = -1, z1 = 1 }


areStudCellsFlat : Island -> Grid -> Float -> List ( Int, Int ) -> Bool
areStudCellsFlat isl grid expectedY cells =
    List.all
        (\( cx, cz ) ->
            let
                wx =
                    isl.x + (toFloat cx + 0.5) * IslandGrid.studPitch

                wz =
                    isl.z + (toFloat cz + 0.5) * IslandGrid.studPitch
            in
            IslandGrid.surfaceAtWorld isl grid wx wz
                == Just IslandGrid.Studded
                && abs (IslandGrid.brickHeightAt isl grid wx wz - expectedY)
                < 1.0e-6
        )
        cells


type alias TownPart =
    { items : List Item
    , obstacles : List Obstacle
    }


{-| A town: the hall on the square at the town's bearing, the houses either
side of it round the island (in two rows facing the path between them where
the grass band is wide enough, else one row facing the sea), the spur of
path to the pier, street lamps by the square and flowers by some doors.
-}
townCluster : Look -> Island -> Grid -> List Obstacle -> Town -> Random.Seed -> ( TownPart, Random.Seed )
townCluster look isl grid blocked town seed0 =
    let
        ( rIn, rOut ) =
            grassBand isl

        twoRows =
            rOut - rIn >= 11

        -- Radii of the path and of the rows of buildings: each row's doors
        -- are 3.5 m (5 studs) from the path, so inner and outer frontage tiles
        -- (at 2.8 m +/- 0.7 m) meet along the path without overlapping.
        ( pathR, innerR, outerR ) =
            if twoRows then
                ( 0.5 * (rIn + rOut), 0.5 * (rIn + rOut) - 3.5, 0.5 * (rIn + rOut) + 3.5 )

            else
                ( rIn + 5.55, rIn + 2.4, rIn + 2.4 )

        b0 =
            town.bearing

        ( count, seed1 ) =
            Random.step (Random.int 4 6) seed0

        styleGen =
            Random.uniform Cottage [ TownHouse, LongHouse, Warehouse, StoneHouse, Cottage, TownHouse ]

        colourGen =
            Random.map2 Tuple.pair (Random.float 0 1) (Random.float -6 6)

        ( styles, seed2 ) =
            Random.step (Random.list 10 styleGen) seed1

        ( colours, seed3 ) =
            Random.step (Random.list 12 colourGen) seed2

        -- The tavern comes first, so every town has one by the square.
        houseStyles =
            Tavern :: styles

        pickColour pick list fallback =
            List.drop (min (List.length list - 1) (floor (pick * toFloat (List.length list)))) list |> List.head |> Maybe.withDefault fallback

        hallHalf =
            Tuple.first Decor.hallHalfSize

        -- Lanes of houses out from the square, right and left of the hall
        -- (and, with two rows, right and left of the spur across the path):
        -- each house goes on the open lane that reaches least far, 0.6 m past
        -- its last house; a lane closes where a house would not fit.
        lanes =
            if twoRows then
                [ { r = innerR, dir = 1, extent = hallHalf }
                , { r = innerR, dir = -1, extent = hallHalf }
                , { r = outerR, dir = 1, extent = 2.4 }
                , { r = outerR, dir = -1, extent = 2.4 }
                ]

            else
                [ { r = innerR, dir = 1, extent = hallHalf }
                , { r = innerR, dir = -1, extent = hallHalf }
                ]

        spur =
            Corridor { bearing = b0, half = 2.5, from = pathR }

        footprintClear ( r, u ) halfW halfD =
            let
                b =
                    b0 + u / r * 180 / pi

                corner dr du =
                    polar isl (b + du / (r + dr) * 180 / pi) (r + dr)

                corners =
                    [ corner 0 0
                    , corner halfD halfW
                    , corner halfD -halfW
                    , corner -halfD halfW
                    , corner -halfD -halfW
                    ]
            in
            r - halfD >= rIn - 0.5 && r + halfD <= rOut + 0.3 && List.all (isClear isl (spur :: blocked)) corners

        rawSpotOf ( r, u ) facingOut jitter =
            let
                b =
                    b0 + u / r * 180 / pi

                ( x, z ) =
                    polar isl b r

                bearing =
                    if facingOut then
                        b + jitter

                    else
                        b + 180 + jitter
            in
            { x = x, y = 0, z = z, bearing = bearing }

        spotOf prop ( r, u ) facingOut jitter =
            snapSpotFor prop isl grid (rawSpotOf ( r, u ) facingOut jitter)

        hallPropName =
            Decor.hallProp look.snow

        ( hallItems, hallOccupied ) =
            case tryFindFlatSpotWith (\spot -> areStudCellsFlat isl grid spot.y (buildingStudCells isl 8 6 spot)) hallPropName Decor.hallHalfSize isl grid (rawSpotOf ( innerR, 0 ) True 0) of
                Just hallSpot ->
                    ( [ item hallPropName 15 5 9 hallSpot ]
                    , Set.fromList (buildingStudCells isl 8 6 hallSpot)
                    )

                Nothing ->
                    ( [], Set.empty )

        pack styleLeft open occupied placed =
            case ( styleLeft, List.sortBy .extent open ) of
                ( style :: rest, lane :: others ) ->
                    if List.length placed >= count then
                        ( placed, occupied )

                    else
                        let
                            ( hw, hd ) =
                                Decor.houseHalfSize style

                            ( w, d ) =
                                ( round (2 * hw / IslandGrid.studPitch), round (2 * hd / IslandGrid.studPitch) )

                            u =
                                lane.dir * (lane.extent + 0.6 + hw)

                            facingOut =
                                not twoRows || lane.r < pathR

                            ( wallPick, jitter ) =
                                List.drop (List.length placed) colours |> List.head |> Maybe.withDefault ( 0.5, 0 )

                            prop =
                                Decor.houseProp look.snow style

                            houseSpot =
                                spotOf prop ( lane.r, u ) facingOut jitter

                            cells =
                                buildingStudCells isl w d houseSpot

                            cellsFree =
                                not (List.any (\c -> Set.member c occupied) cells)

                            fitsTerrain =
                                footprintClear ( lane.r, u ) hw hd
                                    && IslandGrid.isFlatFootprint isl grid ( hw, hd ) houseSpot.bearing ( houseSpot.x, houseSpot.z )
                                    && areStudCellsFlat isl grid houseSpot.y cells
                        in
                        if fitsTerrain && cellsFree then
                            let
                                nextOccupied =
                                    List.foldl Set.insert occupied cells
                            in
                            pack rest ({ lane | extent = lane.extent + 0.6 + 2 * hw } :: others) nextOccupied (placed ++ [ { style = style, slot = ( lane.r, u ), wallPick = wallPick, spot = houseSpot } ])

                        else if style /= Cottage && style /= Tavern then
                            -- A narrow cottage may still fit where this did not.
                            pack (Cottage :: rest) open occupied placed

                        else if lane.extent + IslandGrid.studPitch < pi * lane.r then
                            pack styleLeft ({ lane | extent = lane.extent + IslandGrid.studPitch } :: others) occupied placed

                        else
                            pack styleLeft others occupied placed

                _ ->
                    ( placed, occupied )

        ( placeHouses, housesOccupied ) =
            pack houseStyles lanes hallOccupied []

        houses =
            List.map
                (\h ->
                    let
                        prop =
                            Decor.houseProp look.snow h.style
                    in
                    { style = h.style
                    , slot = h.slot
                    , item = item prop (pickColour h.wallPick look.walls 15) 4.5 6 h.spot
                    }
                )
                placeHouses

        spurStart =
            if twoRows then
                pathR + 1.4

            else
                pathR + 0.7

        spurTiles =
            List.range 1 (floor ((rOut - 0.6 - spurStart) / 2.8))
                |> List.foldl
                    (\k ( occ, acc ) ->
                        let
                            baseR =
                                spurStart + 2.8 * (toFloat k - 0.5)

                            tryR offsets =
                                case offsets of
                                    [] ->
                                        Nothing

                                    dr :: rest ->
                                        let
                                            r =
                                                baseR + dr
                                        in
                                        if r > rOut - 0.6 then
                                            Nothing

                                        else
                                            let
                                                ( x, z ) =
                                                    polar isl b0 r

                                                spot =
                                                    snapSpotFor "dec:tile" isl grid { x = x, y = 0, z = z, bearing = b0 + 90 }

                                                cells =
                                                    tileStudCells isl spot
                                            in
                                            if List.any (\c -> Set.member c occ) cells || not (areStudCellsFlat isl grid spot.y cells) then
                                                tryR rest

                                            else
                                                Just ( spot, cells )
                        in
                        case tryR [ 0, 0.7, 1.4 ] of
                            Just ( spot, cells ) ->
                                ( List.foldl Set.insert occ cells
                                , item "dec:tile" look.path 1.6 0.3 spot :: acc
                                )

                            Nothing ->
                                ( occ, acc )
                    )
                    ( housesOccupied, [] )
                |> Tuple.second
                |> List.reverse

        lamps =
            [ smallItem "dec:lamp" 16 (spotOf "dec:lamp" ( pathR + 1.2, -1.4 ) True 0)
            , smallItem "dec:lamp" 16 (spotOf "dec:lamp" ( pathR + 1.2, 1.4 ) True 0)
            ]

        flowerBeds =
            if look.flowers then
                houses
                    |> List.indexedMap
                        (\k h ->
                            let
                                ( r, u ) =
                                    h.slot

                                side =
                                    if r < pathR || not twoRows then
                                        2.0

                                    else
                                        -2.0
                            in
                            if modBy 2 k == 1 then
                                Just (smallItem "dec:flowers" 16 (spotOf "dec:flowers" ( r + side, u + 1.0 ) True 0))

                            else
                                Nothing
                        )
                    |> List.filterMap identity

            else
                []

        disc ( r, u ) reach =
            let
                ( x, z ) =
                    polar isl (b0 + u / r * 180 / pi) r
            in
            Disc { x = x, z = z, r = reach }

        reachU =
            List.map (\h -> abs (Tuple.second h.slot) + 2.5) houses
                |> List.maximum
                |> Maybe.withDefault 4
                |> max (hallHalf + 1)

        pathDiscs =
            List.range (negate (ceiling (reachU / 2))) (ceiling (reachU / 2))
                |> List.map (\k -> disc ( pathR, 2 * toFloat k ) 1.8)

        obstacles =
            Sector { bearing = b0, half = 30 }
                :: Corridor { bearing = b0, half = 3, from = pathR - 1 }
                :: disc ( innerR, 0 ) 5.2
                :: List.map
                    (\h ->
                        let
                            ( hw, hd ) =
                                Decor.houseHalfSize h.style
                        in
                        disc h.slot (sqrt (hw * hw + hd * hd) + 1.3)
                    )
                    houses
                ++ pathDiscs
    in
    ( { items = hallItems ++ List.map .item houses ++ spurTiles ++ lamps ++ flowerBeds
      , obstacles = obstacles
      }
    , seed3
    )



-- FARMS


{-| A barn with hay and a fence on a harbour island of a farming biome, on
the first clear spot of the band.
-}
farmOf : Island -> Grid -> List Obstacle -> Random.Seed -> ( { items : List Item, obstacles : List Obstacle }, Random.Seed )
farmOf isl grid obstacles seed0 =
    let
        ( draws, seed1 ) =
            Random.step (Random.list 40 (bandPoint isl)) seed0

        barnHalfSize =
            ( 80 * Scenery.metersPerLdu, 60 * Scenery.metersPerLdu )

        fits p =
            let
                b =
                    bearingOf isl p

                barnSpot =
                    snapSpotFor "barn" isl grid { x = Tuple.first p, y = 0, z = Tuple.second p, bearing = b }
            in
            inBand isl 4 p
                && isClear isl obstacles p
                && IslandGrid.isFlatFootprint isl grid barnHalfSize barnSpot.bearing ( barnSpot.x, barnSpot.z )
    in
    case List.head (List.filter fits draws) of
        Just p ->
            let
                b =
                    bearingOf isl p

                r =
                    radiusOf isl p

                spotAt prop dr du facing =
                    let
                        bb =
                            b + du / r * 180 / pi

                        ( x, z ) =
                            polar isl bb (r + dr)
                    in
                    snapSpotFor prop isl grid { x = x, y = 0, z = z, bearing = bb + facing }
            in
            ( { items =
                    [ item "barn" 16 3.6 3.4 (spotAt "barn" 0 0 0)
                    , item "hayBale" 16 1.6 2 (spotAt "hayBale" 1.5 4.2 30)
                    , item "dec:fence" 16 2 1 (spotAt "dec:fence" 3.4 -2.5 0)
                    , item "dec:fence" 16 2 1 (spotAt "dec:fence" 3.4 1.0 0)
                    ]
              , obstacles = [ Disc { x = Tuple.first p, z = Tuple.second p, r = 6.5 } ]
              }
            , seed1
            )

        Nothing ->
            ( { items = [], obstacles = [] }, seed1 )
