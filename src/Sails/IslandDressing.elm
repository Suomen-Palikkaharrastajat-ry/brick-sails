module Sails.IslandDressing exposing
    ( IslandPlan, Item, Spot, Obstacle(..), PlotPlan
    , plans, planIsland, plotItem, plotMarkerProp, isPlotMarker, treeCap, grassBand, treeSpacing, isClear, smallPropRange
    , propParity, landmarkSpot
    )

{-| What stands on each island: its trees, dockhouses, buildable plots, rocks,
undergrowth and landmark, as a list of brick props (`Sails.IslandDecor`) with
where each stands (`Item`).

Placement (`planIsland`) is a pure function of the archipelago and the
island's index, seeded by the map code, so every seat of a room sees the
same islands (it looks at the docks of every route, not one seat's):

  - each harbour pier gets one small dockhouse (`Cottage`) on a flat
    `Studded` terrace beside the pier;
  - `Hub` and `HarbourIsle` islands get 2–3 buildable `PlotPlan`s and
    `TreasureIsle` one where it has room (`placePlots`), on flat `Studded`
    cells in `grassBand` clear of the chest and the land treasure's X,
    marked with a pad (`plotItem`) and reserved in `obstacles`;
  - the trees grow in two or three seeded groves in the grass band
    (`grassBand`), Poisson style (darts kept at least `treeSpacing`, 3 m,
    apart), then a few loose trees, up to `treeCap` per island role, of the
    biome's kinds (`Sails.IslandDecor.treeKinds`) in the season's leaves;
  - they keep clear (`isClear`) of every dock of every route on the island
    and its pier corridor, every dockhouse and plot, the treasure and the
    hub's landmark;
  - bushes and flowers are small props, drawn only within
    `smallPropRange` of the camera.

`Sails.IslandMesh` plans every island once per voyage and merges the far
look of the props into one mesh per island; `Sails.Render` draws the real
bricks of the islands near the camera.

@docs IslandPlan, Item, Spot, Obstacle, PlotPlan
@docs plans, planIsland, plotItem, plotMarkerProp, isPlotMarker, treeCap, grassBand, treeSpacing, isClear, smallPropRange
@docs propParity, landmarkSpot

-}

import Game.MapParams as MapParams exposing (Biome(..), MapParams)
import Random
import Sails.Archipelago exposing (Archipelago)
import Sails.IslandDecor as Decor exposing (HouseStyle(..), Look, TreeKind(..))
import Sails.IslandGrid as IslandGrid exposing (Grid)
import Sails.IslandTemplates as IslandTemplates
import Sails.Scenery as Scenery
import Sails.Types exposing (Island, IslandRole(..))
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


{-| A buildable plot on an island: its unique id, island index, snapped world
spot, and stud footprint (`widthStuds` x `depthStuds`).
-}
type alias PlotPlan =
    { id : String
    , island : Int
    , spot : Spot
    , widthStuds : Int
    , depthStuds : Int
    }


{-| One island's dressing: the trees (also among the items), the obstacles
they kept clear of, every item, and the buildable plots.
-}
type alias IslandPlan =
    { index : Int
    , island : Island
    , trees : List ( Spot, TreeKind )
    , obstacles : List Obstacle
    , items : List Item
    , plots : List PlotPlan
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


{-| The plot pad dressing item for a `PlotPlan` (`plotMarkerProp`): its
reach is half the pad's side (2.1 m for 6 x 6 studs, 1.4 m for 4 x 4).
-}
plotItem : PlotPlan -> Item
plotItem plot =
    let
        prop =
            plotMarkerProp plot

        reach =
            if prop == "dec:plot" then
                2.1

            else
                1.4
    in
    item prop 16 reach 0.28 plot.spot


{-| The prop of a plot's pad: `"dec:plot"` (a 6 x 6 plate) for the plots
placed here, `"dec:plot:4x4"` (a 4 x 4 plate) for a 4 x 4 plot, as a fallen
cottage leaves (`Sails.Structures.ruinPlot`).
-}
plotMarkerProp : PlotPlan -> String
plotMarkerProp plot =
    if plot.widthStuds == 4 && plot.depthStuds == 4 then
        "dec:plot:4x4"

    else
        "dec:plot"


{-| Whether a prop is a plot's pad (`plotMarkerProp`), of any size.
-}
isPlotMarker : String -> Bool
isPlotMarker prop =
    prop == "dec:plot" || String.startsWith "dec:plot:" prop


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

        dockCorridors =
            List.concatMap
                (\b ->
                    [ Corridor { bearing = b, half = 3.2, from = 0.45 * isl.radius }
                    , Corridor { bearing = IslandGrid.snapBearing90 b, half = 3.2, from = 0.45 * isl.radius }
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

        landTreasureReserve =
            if isl.role /= Skerry then
                let
                    ( rIn, rOut ) =
                        grassBand isl

                    mid =
                        0.5 * (rIn + rOut)

                    bearing =
                        toFloat (modBy 4 (abs (round (isl.x * 7 + isl.z * 13)))) * 90

                    ( lx, lz ) =
                        polar isl bearing mid

                    ( sx, sz ) =
                        case IslandGrid.snapToWorldStud { evenX = False, evenZ = False } isl grid ( lx, lz ) of
                            Just stud ->
                                ( stud.x, stud.z )

                            Nothing ->
                                ( lx, lz )
                in
                [ Disc { x = sx, z = sz, r = 3.6 } ]

            else
                []

        fixedObstacles =
            dockObstacles ++ treasureObstacles ++ landmarkObstacles ++ landTreasureReserve

        ( dockhouses, seed1 ) =
            placeDockhouses look isl grid (dockCorridors ++ treasureObstacles ++ landmarkObstacles) docks seed0

        settled =
            fixedObstacles ++ dockhouses.obstacles

        -- The plots of a hub or harbour isle come before its trees. A
        -- treasure isle's one plot goes in a gap between its few trees,
        -- so its small grass band keeps the trees (and the land
        -- treasure's X among them) it always had; with no gap wide
        -- enough, the plot takes a spot of its own and the trees in its
        -- way give way to it (none grows anywhere new).
        ( earlyPlots, seed2 ) =
            if isl.role == TreasureIsle then
                ( { plots = [], obstacles = [] }, seed1 )

            else
                placePlots index isl grid settled dockhouses.occupied seed1

        ( grown, seed3 ) =
            placeTrees map isl grid (settled ++ earlyPlots.obstacles) seed2

        ( plotRes, trees ) =
            if isl.role == TreasureIsle then
                let
                    ( inGap, _ ) =
                        placePlots index
                            isl
                            grid
                            (settled ++ List.map (\( t, _ ) -> Disc { x = t.x, z = t.z, r = treeClearOfPlot }) grown)
                            dockhouses.occupied
                            seed3
                in
                if List.isEmpty inGap.plots then
                    let
                        ( first, _ ) =
                            placePlots index isl grid settled dockhouses.occupied seed1

                        clearOfPlots ( t, _ ) =
                            List.all (\pl -> (t.x - pl.spot.x) ^ 2 + (t.z - pl.spot.z) ^ 2 >= treeClearOfPlot ^ 2) first.plots
                    in
                    ( first, List.filter clearOfPlots grown )

                else
                    ( inGap, grown )

            else
                ( earlyPlots, grown )

        obstacles =
            settled ++ plotRes.obstacles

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
    , items = landmark ++ dockhouses.items ++ List.map plotItem plotRes.plots ++ treeItems ++ rockItems ++ undergrowth
    , plots = plotRes.plots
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


spiralOffsets : List ( Int, Int )
spiralOffsets =
    List.range -12 12
        |> List.concatMap (\dx -> List.map (\dz -> ( dx, dz )) (List.range -12 12))
        |> List.sortBy (\( dx, dz ) -> dx * dx + dz * dz)


findFirst : (a -> Maybe b) -> List a -> Maybe b
findFirst fn xs =
    case xs of
        [] ->
            Nothing

        x :: rest ->
            case fn x of
                Just y ->
                    Just y

                Nothing ->
                    findFirst fn rest


tryFindFlatSpotWith : (Spot -> Bool) -> String -> ( Float, Float ) -> Island -> Grid -> Spot -> Maybe Spot
tryFindFlatSpotWith extraCheck prop halfSize isl grid s =
    let
        bearing =
            IslandGrid.snapBearing90 s.bearing

        parity =
            propParity prop bearing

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
    findFirst tryOffset spiralOffsets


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



-- DOCKHOUSES & PLOTS


{-| How far (m) a treasure isle's plot, placed after its trees, keeps its
centre from each tree's: as far as the trees keep from a large plot placed
before them (its obstacle disc).
-}
treeClearOfPlot : Float
treeClearOfPlot =
    3.8


{-| Half the side (m) of a square plot `side` studs across.
-}
plotHalfSize : Int -> ( Float, Float )
plotHalfSize side =
    ( toFloat side * 10 * Scenery.metersPerLdu, toFloat side * 10 * Scenery.metersPerLdu )


{-| One small dockhouse (`Cottage`) near each distinct harbour pier on an
island, snapped to flat `Studded` cells via `areStudCellsFlat`.
-}
placeDockhouses :
    Look
    -> Island
    -> Grid
    -> List Obstacle
    -> List Float
    -> Random.Seed
    -> ( { items : List Item, obstacles : List Obstacle, occupied : Set ( Int, Int ) }, Random.Seed )
placeDockhouses look isl grid blocked docks seed0 =
    let
        distinctDocks =
            List.foldl
                (\b acc ->
                    if List.any (\other -> angleApart b other < 10) acc then
                        acc

                    else
                        acc ++ [ b ]
                )
                []
                docks

        ( rIn, rOut ) =
            grassBand isl

        rMid =
            0.5 * (rIn + rOut)

        prop =
            Decor.houseProp look.snow Cottage

        halfSize =
            Decor.houseHalfSize Cottage

        ( colourPicks, seed1 ) =
            Random.step (Random.list (max 1 (List.length distinctDocks)) (Random.float 0 1)) seed0

        pickWall pick =
            List.drop (min (List.length look.walls - 1) (floor (pick * toFloat (List.length look.walls)))) look.walls
                |> List.head
                |> Maybe.withDefault 15

        tryDock b wallPick ( accItems, accObs, occ ) =
            let
                candidates =
                    [ ( rMid, b + 18 )
                    , ( rMid, b - 18 )
                    , ( rMid, b + 28 )
                    , ( rMid, b - 28 )
                    , ( rOut - 3.2, b + 16 )
                    , ( rOut - 3.2, b - 16 )
                    , ( rIn + 2.5, b + 20 )
                    , ( rIn + 2.5, b - 20 )
                    ]

                dockhouseCells spot =
                    rectStudCells isl spot { x0 = -2, x1 = 2, z0 = -2, z1 = 2 }
                        ++ rectStudCells isl spot { x0 = -2, x1 = 2, z0 = 3, z1 = 5 }

                tryCand ( r, ang ) =
                    let
                        ( x, z ) =
                            polar isl ang r

                        raw =
                            { x = x, y = 0, z = z, bearing = b }

                        check spot =
                            let
                                cells =
                                    dockhouseCells spot
                            in
                            isClear isl (accObs ++ blocked) ( spot.x, spot.z )
                                && not (List.any (\c -> Set.member c occ) cells)
                                && areStudCellsFlat isl grid spot.y cells
                    in
                    tryFindFlatSpotWith check prop halfSize isl grid raw
            in
            case List.filterMap tryCand candidates |> List.head of
                Just spot ->
                    let
                        cells =
                            dockhouseCells spot
                    in
                    ( item prop (pickWall wallPick) 4.5 6 spot :: accItems
                    , Disc { x = spot.x, z = spot.z, r = 3.5 } :: accObs
                    , List.foldl Set.insert occ cells
                    )

                Nothing ->
                    ( accItems, accObs, occ )

        ( items, obstacles, occupied ) =
            List.map2 Tuple.pair distinctDocks colourPicks
                |> List.foldl (\( b, pick ) acc -> tryDock b pick acc) ( [], [], Set.empty )
    in
    ( { items = List.reverse items, obstacles = obstacles, occupied = occupied }, seed1 )


{-| Buildable 6 x 6 stud plots on flat `Studded` cells in `grassBand`: 2–3 on
`Hub` and `HarbourIsle`, 1 on `TreasureIsle` and 0 on `Skerry`. A treasure
isle too small for a 6 x 6 plot gets a 4 x 4 one where that fits (none on
the very smallest). Every plot keeps clear of the `blocked` obstacles: the
docks, the chest, the land treasure's X and the landmark (and, on a
treasure isle, its trees, see `planIsland`).
-}
placePlots :
    Int
    -> Island
    -> Grid
    -> List Obstacle
    -> Set ( Int, Int )
    -> Random.Seed
    -> ( { plots : List PlotPlan, obstacles : List Obstacle }, Random.Seed )
placePlots islandIndex isl grid blocked occupied0 seed0 =
    let
        ( targetCount, seed1 ) =
            case isl.role of
                Hub ->
                    Random.step (Random.int 2 3) seed0

                HarbourIsle ->
                    Random.step (Random.int 2 3) seed0

                TreasureIsle ->
                    ( 1, seed0 )

                Skerry ->
                    ( 0, seed0 )

        ( draws, seed2 ) =
            if targetCount > 0 then
                Random.step (Random.list 60 (bandPoint isl)) seed1

            else
                ( [], seed1 )

        -- A plot `side` studs square at the first fitting draw, while the
        -- island still wants one.
        stepDraw side p ( plots, obs, occ ) =
            let
                half =
                    side // 2

                -- How far (m) inside the grass band the plot's centre
                -- keeps: half a large pad's side; a small pad only needs
                -- its own cells flat (checked below), so its centre may
                -- lie anywhere on the narrow band of a treasure isle.
                margin =
                    if side >= 6 then
                        2.1

                    else
                        0

                -- What the trees and other plots keep clear of.
                keepOut =
                    if side >= 6 then
                        3.8

                    else
                        3.1
            in
            if List.length plots >= targetCount then
                ( plots, obs, occ )

            else if not (inBand isl margin p && isClear isl (blocked ++ obs) p) then
                ( plots, obs, occ )

            else
                let
                    b =
                        bearingOf isl p

                    raw =
                        { x = Tuple.first p, y = 0, z = Tuple.second p, bearing = b }

                    plotCells spot =
                        rectStudCells isl spot { x0 = -half, x1 = half, z0 = -half, z1 = half }

                    check spot =
                        let
                            cells =
                                plotCells spot
                        in
                        inBand isl margin ( spot.x, spot.z )
                            && isClear isl (blocked ++ obs) ( spot.x, spot.z )
                            && not (List.any (\c -> Set.member c occ) cells)
                            && areStudCellsFlat isl grid spot.y cells
                in
                case tryFindFlatSpotWith check "dec:plot" (plotHalfSize side) isl grid raw of
                    Just spot ->
                        let
                            cells =
                                plotCells spot

                            plot =
                                { id = "plot:" ++ String.fromInt islandIndex ++ ":" ++ String.fromInt (List.length plots)
                                , island = islandIndex
                                , spot = spot
                                , widthStuds = side
                                , depthStuds = side
                                }
                        in
                        ( plots ++ [ plot ]
                        , Disc { x = spot.x, z = spot.z, r = keepOut } :: obs
                        , List.foldl Set.insert occ cells
                        )

                    Nothing ->
                        ( plots, obs, occ )

        large =
            List.foldl (stepDraw 6) ( [], [], occupied0 ) draws

        -- A treasure isle with no room for a large plot tries a small
        -- one at the draws and then round the middle of its grass band.
        ring =
            let
                ( rIn, rOut ) =
                    grassBand isl
            in
            List.map (\k -> polar isl (15 * toFloat k) (0.5 * (rIn + rOut))) (List.range 0 23)

        ( finalPlots, plotObstacles, _ ) =
            case ( isl.role, large ) of
                ( TreasureIsle, ( [], _, _ ) ) ->
                    List.foldl (stepDraw 4) large (draws ++ ring)

                _ ->
                    large
    in
    ( { plots = finalPlots, obstacles = plotObstacles }, seed2 )
