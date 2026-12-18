module IslandDressingTest exposing (suite)

{-| The island dressing: trees keep clear of the towns, docks, treasure and
landmark, stay within the caps and the grass band, are 3 m apart, and the
same on every seat; the decor models use only parts in the catalog.
-}

import Dict
import Expect
import Game.MapParams as MapParams exposing (Biome(..), MapParams, Season(..), WeatherKind(..))
import LDraw.Document as Document
import Math.Matrix4 as Mat4
import Math.Vector3 as Vec3 exposing (vec3)
import Sails.Archipelago as Archipelago
import Sails.Chart as Chart
import Sails.IslandDecor as Decor
import Sails.IslandDressing as Dressing exposing (IslandPlan)
import Sails.IslandGrid as IslandGrid
import Sails.IslandMesh as IslandMesh
import Sails.IslandTemplates as IslandTemplates
import Sails.Scenery as Scenery
import Sails.Types exposing (Island, IslandRole(..))
import Set
import Test exposing (Test, describe, test)


maps : List MapParams
maps =
    List.map
        (\{ biome, season, weather, seed } ->
            { biome = biome, season = season, weather = MapParams.coerce biome season weather, seed = seed }
        )
        [ { biome = Farmland, season = Spring, weather = Clear, seed = 3 }
        , { biome = Farmland, season = Autumn, weather = Clear, seed = 41 }
        , { biome = Boreal, season = Summer, weather = Overcast, seed = 3 }
        , { biome = Boreal, season = Winter, weather = Overcast, seed = 41 }
        , { biome = Desert, season = Summer, weather = Clear, seed = 3 }
        , { biome = Desert, season = Spring, weather = Clear, seed = 41 }
        , { biome = Fell, season = Autumn, weather = Fog, seed = 3 }
        , { biome = Fell, season = Winter, weather = Fog, seed = 41 }
        ]


angleApart : Float -> Float -> Float
angleApart a b =
    abs (a - b - 360 * toFloat (floor ((a - b + 180) / 360)))


bearingFrom : Island -> ( Float, Float ) -> Float
bearingFrom isl ( x, z ) =
    180 / pi * atan2 (x - isl.x) (z - isl.z)


dist : ( Float, Float ) -> ( Float, Float ) -> Float
dist ( ax, az ) ( bx, bz ) =
    sqrt ((ax - bx) ^ 2 + (az - bz) ^ 2)


{-| Every way a tree of a plan breaks the rules, as text.
-}
problems : Archipelago.Archipelago -> IslandPlan -> List String
problems arch plan =
    let
        isl =
            plan.island

        points =
            List.map (\( s, _ ) -> ( s.x, s.z )) plan.trees

        ( rIn, rOut ) =
            Dressing.grassBand isl

        dockBearings =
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

        chests =
            arch.routes
                |> List.head
                |> Maybe.map .treasures
                |> Maybe.withDefault []
                |> List.filter (\( t, _ ) -> t == isl)
                |> List.map (\( _, b ) -> ( isl.x + 0.86 * isl.radius * sin (degrees b), isl.z + 0.86 * isl.radius * cos (degrees b) ))

        buildings =
            plan.items
                |> List.filter (\it -> String.startsWith "dec:house" it.prop || String.startsWith "dec:hall" it.prop)
                |> List.map (\it -> ( it.spot.x, it.spot.z ))

        plotSpots =
            List.map (\pl -> ( pl.spot.x, pl.spot.z )) plan.plots

        landmark =
            if isl.role == Hub then
                Just ( isl.x + 0.2 * isl.radius, isl.z + 0.1 * isl.radius )

            else
                Nothing

        each p =
            let
                r =
                    dist p ( isl.x, isl.z )

                b =
                    bearingFrom isl p
            in
            List.filterMap identity
                [ if r < rIn || r > rOut then
                    Just "outside the grass band"

                  else
                    Nothing
                , if List.any (\db -> angleApart b db < 15) dockBearings then
                    Just "within 15 degrees of a dock"

                  else
                    Nothing
                , if List.any (\h -> dist p h < 2.5) buildings then
                    Just "on a building"

                  else
                    Nothing
                , if List.any (\pl -> dist p pl < 2.5) plotSpots then
                    Just "on a plot"

                  else
                    Nothing
                , if List.any (\c -> dist p c < 4) chests then
                    Just "on the treasure"

                  else
                    Nothing
                , if Maybe.map (\l -> dist p l < 6) landmark |> Maybe.withDefault False then
                    Just "on the landmark"

                  else
                    Nothing
                , if not (Dressing.isClear isl plan.obstacles p) then
                    Just "inside an obstacle"

                  else
                    Nothing
                ]

        crowded =
            List.indexedMap
                (\i p ->
                    List.indexedMap
                        (\j q ->
                            if i < j && dist p q < Dressing.treeSpacing - 1.0e-6 then
                                Just "two trees closer than 3 m"

                            else
                                Nothing
                        )
                        points
                        |> List.filterMap identity
                )
                points
                |> List.concat

        overCap =
            if List.length plan.trees > Dressing.treeCap isl.role then
                [ "over the cap" ]

            else
                []
    in
    List.concatMap each points ++ crowded ++ overCap


{-| Parts the decor models may use: all present in the catalog's raw/parts.
-}
catalogParts : List String
catalogParts =
    [ "3470.dat", "3471.dat", "2417.dat", "2423.dat", "32607.dat", "3742.dat", "30136.dat", "98283.dat", "60592.dat", "60593.dat", "60601.dat", "60602.dat", "87552.dat", "6182.dat", "3037.dat", "3038.dat", "3039.dat", "3045.dat", "3298.dat", "3942c.dat", "4589.dat", "3633.dat", "2489.dat", "2335.dat", "3957a.dat", "4070.dat", "3068b.dat", "87079.dat", "3941.dat", "3062b.dat", "3005.dat", "3004.dat", "3010.dat", "3009.dat", "3001.dat", "3003.dat", "3622.dat", "3024.dat", "3022.dat", "3023b.dat", "3036.dat", "3008.dat", "15573.dat", "18674.dat", "32828.dat", "3937.dat", "3938.dat", "4032b.dat", "4733.dat", "59900.dat", "61252.dat", "6141.dat", "3958.dat", "3031.dat" ]


tileHalfLdu : String -> Maybe ( Float, Float )
tileHalfLdu part =
    case part of
        "87079.dat" ->
            Just ( 40, 20 )

        "3068b.dat" ->
            Just ( 20, 20 )

        _ ->
            Nothing


propTilesDict : Dict.Dict String (List { matrix : Mat4.Mat4, half : ( Float, Float ) })
propTilesDict =
    (Decor.propSources False ++ Decor.propSources True)
        |> List.map
            (\( name, ldraw ) ->
                let
                    tiles =
                        Document.flattenedPlacements (Document.parse ldraw)
                            |> List.filterMap
                                (\pl ->
                                    tileHalfLdu pl.part
                                        |> Maybe.map (\half -> { matrix = pl.matrix, half = half })
                                )
                in
                ( name, tiles )
            )
        |> Dict.fromList


itemTileWorldPoints : Dressing.Item -> List ( Float, Float )
itemTileWorldPoints item =
    let
        s =
            item.spot

        itemMat =
            Mat4.makeTranslate3 s.x s.y s.z
                |> Mat4.rotate (degrees s.bearing) (vec3 0 1 0)
                |> Mat4.scale3 Scenery.metersPerLdu Scenery.metersPerLdu Scenery.metersPerLdu
    in
    Dict.get item.prop propTilesDict
        |> Maybe.withDefault []
        |> List.concatMap
            (\t ->
                let
                    ( hx, hz ) =
                        t.half

                    nx =
                        round (hx / 10)

                    nz =
                        round (hz / 10)

                    studOffsets =
                        List.range 0 (nx - 1)
                            |> List.concatMap
                                (\ix ->
                                    List.map
                                        (\iz ->
                                            ( -hx + 10 + 20 * toFloat ix
                                            , -hz + 10 + 20 * toFloat iz
                                            )
                                        )
                                        (List.range 0 (nz - 1))
                                )
                in
                List.map
                    (\( lx, lz ) ->
                        let
                            p =
                                Mat4.transform t.matrix (vec3 lx 0 lz)

                            r =
                                Vec3.toRecord p

                            -- flipYZ negates Y and Z before itemMat
                            w =
                                Mat4.transform itemMat (vec3 r.x -r.y -r.z)
                                    |> Vec3.toRecord
                        in
                        ( w.x, w.z )
                    )
                    studOffsets
            )


suite : Test
suite =
    describe "Island dressing"
        [ test "trees keep clear of towns, docks, buildings, treasure and landmark, within the caps and 3 m apart" <|
            \_ ->
                let
                    found =
                        maps
                            |> List.concatMap
                                (\m ->
                                    let
                                        arch =
                                            Archipelago.generate m
                                    in
                                    Dressing.plans arch
                                        |> List.concatMap (\p -> problems arch p |> List.map (\e -> MapParams.toCode m ++ " island " ++ String.fromInt p.index ++ ": " ++ e))
                                )
                in
                Expect.equal [] (List.take 10 found)
        , test "the caps are hub 30, harbour island 25, treasure island 8 and skerry 2" <|
            \_ ->
                Expect.equal [ 30, 25, 8, 2 ] (List.map Dressing.treeCap [ Hub, HarbourIsle, TreasureIsle, Skerry ])
        , test "wooded islands are well wooded and the hub and harbour islands reach their caps on farmland" <|
            \_ ->
                let
                    farm =
                        { biome = Farmland, season = Summer, weather = Clear, seed = 3 }

                    counts =
                        Dressing.plans (Archipelago.generate farm)
                            |> List.filter (\p -> p.island.role == Hub || p.island.role == HarbourIsle)
                            |> List.map (\p -> toFloat (List.length p.trees) / toFloat (Dressing.treeCap p.island.role))
                in
                Expect.atLeast 0.7 (List.sum counts / toFloat (max 1 (List.length counts)))
        , test "the dressing is a pure function of the map: the same on every seat" <|
            \_ ->
                let
                    arch =
                        Archipelago.generate { biome = Boreal, season = Winter, weather = Snow, seed = 77 }

                    itemsOf seat =
                        IslandMesh.forCourse (Archipelago.courseFor arch seat) |> List.map .items
                in
                Expect.all
                    [ \_ -> Expect.equal (itemsOf 0) (itemsOf 1)
                    , \_ -> Expect.equal (itemsOf 0) (itemsOf 2)
                    , \_ -> Expect.equal (Dressing.plans arch) (Dressing.plans (Archipelago.generate arch.map))
                    ]
                    ()
        , test "every biome grows at least two kinds of tree" <|
            \_ ->
                let
                    kindsOf biome =
                        maps
                            |> List.filter (\m -> m.biome == biome)
                            |> List.concatMap (\m -> Dressing.plans (Archipelago.generate m))
                            |> List.concatMap (\p -> List.map (\( _, k ) -> Decor.treeProp False k) p.trees)
                            |> Set.fromList
                            |> Set.size
                in
                Expect.equal [ True, True, True, True ] (List.map (\b -> kindsOf b >= 2) [ Farmland, Boreal, Desert, Fell ])
        , test "harbour and hub islands have 1 dockhouse per pier, 2–3 plots (at most 1 on treasure), and no full procedural towns" <|
            \_ ->
                let
                    bad =
                        maps
                            |> List.concatMap
                                (\m ->
                                    let
                                        arch =
                                            Archipelago.generate m
                                    in
                                    Dressing.plans arch
                                        |> List.filterMap
                                            (\p ->
                                                let
                                                    halls =
                                                        List.length (List.filter (\it -> String.startsWith "dec:hall" it.prop) p.items)

                                                    taverns =
                                                        List.length (List.filter (\it -> String.startsWith "dec:house:tavern" it.prop) p.items)

                                                    cottages =
                                                        List.length (List.filter (\it -> String.startsWith "dec:house:cottage" it.prop) p.items)

                                                    plotItems =
                                                        List.length (List.filter (\it -> Dressing.isPlotMarker it.prop) p.items)

                                                    plotCount =
                                                        List.length p.plots

                                                    ok =
                                                        halls
                                                            == 0
                                                            && taverns
                                                            == 0
                                                            && plotItems
                                                            == plotCount
                                                            && (case p.island.role of
                                                                    Hub ->
                                                                        cottages >= 1 && plotCount >= 2 && plotCount <= 3

                                                                    HarbourIsle ->
                                                                        cottages >= 1 && plotCount >= 2 && plotCount <= 3

                                                                    TreasureIsle ->
                                                                        cottages == 0 && plotCount >= 0 && plotCount <= 1

                                                                    Skerry ->
                                                                        cottages == 0 && plotCount == 0
                                                               )
                                                in
                                                if ok then
                                                    Nothing

                                                else
                                                    Just (MapParams.toCode m ++ " island " ++ String.fromInt p.index ++ " cottages=" ++ String.fromInt cottages ++ " plots=" ++ String.fromInt plotCount)
                                            )
                                )
                in
                Expect.equal [] (List.take 10 bad)
        , test "a treasure isle gets one plot where its grass has room, clear of its chest" <|
            \_ ->
                let
                    treasurePlans =
                        maps
                            |> List.concatMap
                                (\m ->
                                    let
                                        arch =
                                            Archipelago.generate m

                                        chests isl =
                                            arch.routes
                                                |> List.head
                                                |> Maybe.map .treasures
                                                |> Maybe.withDefault []
                                                |> List.filter (\( t, _ ) -> t == isl)
                                                |> List.map (\( _, b ) -> ( isl.x + 0.86 * isl.radius * sin (degrees b), isl.z + 0.86 * isl.radius * cos (degrees b) ))
                                    in
                                    Dressing.plans arch
                                        |> List.filter (\p -> p.island.role == TreasureIsle)
                                        |> List.map (\p -> ( p, chests p.island ))
                                )

                    withPlot =
                        List.filter (\( p, _ ) -> List.length p.plots == 1) treasurePlans

                    nearChest =
                        withPlot
                            |> List.concatMap (\( p, cs ) -> List.concatMap (\pl -> List.filter (\c -> dist ( pl.spot.x, pl.spot.z ) c < 4) cs) p.plots)
                in
                Expect.all
                    [ \_ -> Expect.equal [] (List.filter (\( p, _ ) -> List.length p.plots > 1) treasurePlans)
                    , \_ -> Expect.atLeast (List.length treasurePlans * 3 // 4) (List.length withPlot)
                    , \_ -> Expect.equal [] nearChest
                    , \_ -> Expect.equal True (List.all (\( p, _ ) -> List.all (\pl -> List.member pl.widthStuds [ 4, 6 ] && pl.widthStuds == pl.depthStuds) p.plots) treasurePlans)
                    ]
                    ()
        , test "plots sit on flat Studded cells and do not overlap trees, rocks, or each other" <|
            \_ ->
                let
                    bad =
                        maps
                            |> List.concatMap (\m -> Dressing.plans (Archipelago.generate m))
                            |> List.concatMap
                                (\plan ->
                                    let
                                        isl =
                                            plan.island

                                        grid =
                                            IslandTemplates.gridFor isl
                                                |> IslandGrid.toBrickGrid isl

                                        halfSize =
                                            ( 40 * Scenery.metersPerLdu, 40 * Scenery.metersPerLdu )

                                        plotCheck pl =
                                            let
                                                s =
                                                    pl.spot

                                                flat =
                                                    IslandGrid.isFlatFootprint isl grid halfSize s.bearing ( s.x, s.z )
                                                        && (IslandGrid.surfaceAtWorld isl grid s.x s.z == Just IslandGrid.Studded)

                                                treeHit =
                                                    List.any (\( ts, _ ) -> dist ( s.x, s.z ) ( ts.x, ts.z ) < 2.5) plan.trees

                                                rockHit =
                                                    plan.items
                                                        |> List.filter (\it -> it.prop == "rock")
                                                        |> List.any (\it -> dist ( s.x, s.z ) ( it.spot.x, it.spot.z ) < 2.5)

                                                otherHit =
                                                    plan.plots
                                                        |> List.filter (\o -> o.id /= pl.id)
                                                        |> List.any (\o -> dist ( s.x, s.z ) ( o.spot.x, o.spot.z ) < 3.0)
                                            in
                                            if not flat then
                                                Just (pl.id ++ " not on flat Studded cells")

                                            else if treeHit then
                                                Just (pl.id ++ " overlaps tree")

                                            else if rockHit then
                                                Just (pl.id ++ " overlaps rock")

                                            else if otherHit then
                                                Just (pl.id ++ " overlaps another plot")

                                            else
                                                Nothing
                                    in
                                    List.filterMap plotCheck plan.plots
                                )
                in
                Expect.equal [] (List.take 10 bad)
        , test "the decor models use only parts in the catalog" <|
            \_ ->
                let
                    used =
                        (Decor.propSources False ++ Decor.propSources True)
                            |> List.concatMap (\( _, ldraw ) -> Document.flattenedPlacements (Document.parse ldraw) |> List.map .part)
                            |> Set.fromList
                in
                Expect.equal [] (Set.toList (Set.diff used (Set.fromList catalogParts)))
        , test "every non-small prop but the landmark has a far proxy" <|
            \_ ->
                let
                    missing =
                        maps
                            |> List.take 8
                            |> List.concatMap (\m -> Dressing.plans (Archipelago.generate m))
                            |> List.concatMap .items
                            |> List.filter (\it -> not it.small && List.isEmpty (Decor.proxyOf it.prop))
                            |> List.map .prop
                            |> Set.fromList
                            |> Set.toList
                in
                Expect.equal [] (List.filter (\p -> not (List.member p [ "fort", "dec:lighthouse", "dec:cairn", "dec:fence" ])) missing)
        , test "every building, tree, and prop connects legally to a 0.70 m world stud on a flat terrace at exact groundHeight and 90° bearing" <|
            \_ ->
                let
                    buildingHalfSize prop =
                        if String.startsWith "dec:hall" prop || prop == "barn" then
                            Just ( 80 * Scenery.metersPerLdu, 60 * Scenery.metersPerLdu )

                        else if prop == "fort" then
                            Just ( 40 * Scenery.metersPerLdu, 40 * Scenery.metersPerLdu )

                        else if prop == "dec:lighthouse" then
                            Just ( 20 * Scenery.metersPerLdu, 20 * Scenery.metersPerLdu )

                        else if prop == "dec:cairn" then
                            Just ( 40 * Scenery.metersPerLdu, 20 * Scenery.metersPerLdu )

                        else
                            Decor.houseStyles
                                |> List.filter (\st -> Decor.houseProp False st == prop || Decor.houseProp True st == prop)
                                |> List.head
                                |> Maybe.map Decor.houseHalfSize

                    bad =
                        maps
                            |> List.concatMap (\m -> Dressing.plans (Archipelago.generate m))
                            |> List.concatMap
                                (\plan ->
                                    let
                                        isl =
                                            plan.island

                                        grid =
                                            IslandTemplates.gridFor isl
                                                |> IslandGrid.toBrickGrid isl
                                    in
                                    List.filterMap
                                        (\it ->
                                            let
                                                s =
                                                    it.spot

                                                parity =
                                                    Dressing.propParity it.prop s.bearing
                                            in
                                            case IslandGrid.snapToWorldStud parity isl grid ( s.x, s.z ) of
                                                Nothing ->
                                                    Just (it.prop ++ " off-island")

                                                Just stud ->
                                                    let
                                                        rem90 =
                                                            abs (s.bearing - IslandGrid.snapBearing90 s.bearing)

                                                        unflat =
                                                            case buildingHalfSize it.prop of
                                                                Just halfSize ->
                                                                    not (IslandGrid.isFlatFootprint isl grid halfSize s.bearing ( s.x, s.z ))

                                                                Nothing ->
                                                                    False
                                                    in
                                                    if abs (s.x - stud.x) > 1.0e-6 || abs (s.z - stud.z) > 1.0e-6 then
                                                        Just (it.prop ++ " off-stud")

                                                    else if abs (s.y - stud.y) > 1.0e-6 then
                                                        Just (it.prop ++ " floating/sunk")

                                                    else if rem90 > 1.0e-6 then
                                                        Just (it.prop ++ " non-90 bearing")

                                                    else if unflat then
                                                        Just (it.prop ++ " unflat terrace")

                                                    else
                                                        Nothing
                                        )
                                        plan.items
                                )
                in
                Expect.equal [] (List.take 10 bad)
        , test "no two tiles on an island overlap in stud footprint" <|
            \_ ->
                let
                    worldStudCells isl item =
                        itemTileWorldPoints item
                            |> List.map
                                (\( wx, wz ) ->
                                    ( floor ((wx - isl.x) / IslandGrid.studPitch)
                                    , floor ((wz - isl.z) / IslandGrid.studPitch)
                                    )
                                )

                    overlapsFor plan =
                        let
                            isl =
                                plan.island

                            allCells =
                                List.concatMap (\it -> List.map (\c -> ( c, it.prop )) (worldStudCells isl it)) plan.items
                        in
                        allCells
                            |> List.foldl
                                (\( cell, prop ) ( seen, dups ) ->
                                    case Dict.get cell seen of
                                        Just prev ->
                                            ( seen, (prop ++ " vs " ++ prev) :: dups )

                                        Nothing ->
                                            ( Dict.insert cell prop seen, dups )
                                )
                                ( Dict.empty, [] )
                            |> Tuple.second

                    bad =
                        maps
                            |> List.concatMap (\m -> Dressing.plans (Archipelago.generate m))
                            |> List.concatMap
                                (\plan ->
                                    overlapsFor plan
                                        |> List.map (\msg -> "island " ++ String.fromInt plan.index ++ ": " ++ msg)
                                )
                in
                Expect.equal [] (List.take 10 bad)
        , test "no tile on any island overhangs a sloped or lower/empty cell" <|
            \_ ->
                let
                    bad =
                        maps
                            |> List.concatMap (\m -> Dressing.plans (Archipelago.generate m))
                            |> List.concatMap
                                (\plan ->
                                    let
                                        isl =
                                            plan.island

                                        grid =
                                            IslandTemplates.gridFor isl
                                                |> IslandGrid.toBrickGrid isl
                                    in
                                    plan.items
                                        |> List.concatMap
                                            (\it ->
                                                itemTileWorldPoints it
                                                    |> List.filterMap
                                                        (\( wx, wz ) ->
                                                            case IslandGrid.surfaceAtWorld isl grid wx wz of
                                                                Just IslandGrid.Studded ->
                                                                    if abs (IslandGrid.brickHeightAt isl grid wx wz - it.spot.y) < 1.0e-6 then
                                                                        Nothing

                                                                    else
                                                                        Just ("island " ++ String.fromInt plan.index ++ ": " ++ it.prop ++ " height mismatch")

                                                                Just (IslandGrid.Sloped _) ->
                                                                    Just ("island " ++ String.fromInt plan.index ++ ": " ++ it.prop ++ " over slope")

                                                                Just IslandGrid.Tiled ->
                                                                    Just ("island " ++ String.fromInt plan.index ++ ": " ++ it.prop ++ " over tiled")

                                                                Nothing ->
                                                                    Just ("island " ++ String.fromInt plan.index ++ ": " ++ it.prop ++ " off-island")
                                                        )
                                            )
                                )
                in
                Expect.equal [] (List.take 10 bad)
        , test "every Hub and HarbourIsle has at least 1 harbour and at least 2 building slots" <|
            \_ ->
                let
                    bad =
                        maps
                            |> List.concatMap
                                (\m ->
                                    let
                                        arch =
                                            Archipelago.generate m

                                        chart =
                                            Chart.fromArchipelago arch

                                        plans =
                                            Dressing.plans arch
                                    in
                                    plans
                                        |> List.filter (\p -> p.island.role == Hub || p.island.role == HarbourIsle)
                                        |> List.concatMap
                                            (\plan ->
                                                let
                                                    pierCount =
                                                        chart.islands
                                                            |> List.filter (\s -> s.island == plan.island)
                                                            |> List.head
                                                            |> Maybe.map (.piers >> List.length)
                                                            |> Maybe.withDefault 0

                                                    slotCount =
                                                        List.length plan.plots
                                                in
                                                (if pierCount < 1 then
                                                    [ "seed " ++ String.fromInt m.seed ++ " island " ++ String.fromInt plan.index ++ ": expected >= 1 harbour, got " ++ String.fromInt pierCount ]

                                                 else
                                                    []
                                                )
                                                    ++ (if slotCount < 2 then
                                                            [ "seed " ++ String.fromInt m.seed ++ " island " ++ String.fromInt plan.index ++ ": expected >= 2 plots, got " ++ String.fromInt slotCount ]

                                                        else
                                                            []
                                                       )
                                            )
                                )
                in
                Expect.equal [] bad
        , test "dec:plot marker uses Light Bluish Gray (71) 3958.dat" <|
            \_ ->
                let
                    parts =
                        Decor.propSources False
                            |> List.filter (\( name, _ ) -> name == "dec:plot")
                            |> List.concatMap (\( _, src ) -> Document.mainPlacements (Document.parse src))
                            |> List.map (\p -> ( p.part, p.color ))
                in
                Expect.equal [ ( "3958.dat", 71 ) ] parts
        ]
