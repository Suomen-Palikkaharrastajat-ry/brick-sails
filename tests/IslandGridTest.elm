module IslandGridTest exposing (suite)

{-| Unit tests for `Sails.IslandGrid`: plate-to-height mapping, O(1) 90°
rotation symmetry, greedy maximal rectangle merging, outward-wound cliff and
seabed wall triangles, and exact `heightAt` agreement with rendered brick tops.
-}

import Expect
import Math.Vector3 as Vec3
import Sails.Archipelago as Archipelago
import Sails.IslandGrid as IslandGrid exposing (SlopeDir(..), SurfaceKind(..), Tier(..))
import Sails.Physics as Physics
import Sails.Scenery as Scenery
import Sails.Types exposing (Island, IslandRole(..))
import Sails.World as World
import Set
import Test exposing (Test, describe, test)


sampleIsland : Island
sampleIsland =
    { x = 40, z = -25, radius = 20, height = 8, role = Hub }


sampleGrid : IslandGrid.Grid
sampleGrid =
    IslandGrid.fromRows 2.08
        [ "bbbb"
        , "bggb"
        , "bgth"
        , "b..."
        ]


suite : Test
suite =
    describe "Sails.IslandGrid"
        [ test "heightOfPlates matches Physics beachHeight, grassHeight, and summitHeight" <|
            \_ ->
                Expect.all
                    [ \_ -> IslandGrid.heightOfPlates sampleIsland 2 |> Expect.within (Expect.Absolute 1.0e-9) (Physics.beachHeight sampleIsland)
                    , \_ -> IslandGrid.heightOfPlates sampleIsland 6 |> Expect.within (Expect.Absolute 1.0e-9) (Physics.grassHeight sampleIsland)
                    , \_ -> IslandGrid.heightOfPlates sampleIsland 10 |> Expect.within (Expect.Absolute 1.0e-9) (-0.6 + 0.94 * sampleIsland.height)
                    ]
                    ()
        , test "mergeRects partitions every occupied cell without overlap and reduces uniform patches" <|
            \_ ->
                let
                    rects =
                        IslandGrid.mergeRects sampleGrid

                    coveredCells =
                        List.concatMap
                            (\r ->
                                List.concatMap
                                    (\dz -> List.map (\dx -> ( r.x0 + dx, r.z0 + dz )) (List.range 0 (r.w - 1)))
                                    (List.range 0 (r.d - 1))
                            )
                            rects

                    expectedOccupied =
                        List.concatMap
                            (\z ->
                                List.filterMap
                                    (\x -> IslandGrid.cellAt x z sampleGrid |> Maybe.map (\_ -> ( x, z )))
                                    (List.range 0 3)
                            )
                            (List.range 0 3)
                in
                Expect.all
                    [ \_ -> Expect.equal (List.length expectedOccupied) (List.length coveredCells)
                    , \_ -> Expect.equal (Set.fromList expectedOccupied) (Set.fromList coveredCells)
                    , \_ -> Expect.lessThan (List.length expectedOccupied) (List.length rects)
                    ]
                    ()
        , test "rotate90 preserves cell counts and returns to identity after 4 turns" <|
            \_ ->
                let
                    rectGrid =
                        IslandGrid.fromRows 2.0
                            [ "bgs"
                            , "..t"
                            ]

                    four =
                        rectGrid
                            |> IslandGrid.rotate90 1
                            |> IslandGrid.rotate90 1
                            |> IslandGrid.rotate90 1
                            |> IslandGrid.rotate90 1

                    cellsOf g =
                        List.concatMap
                            (\z -> List.map (\x -> IslandGrid.cellAt x z g) (List.range 0 (IslandGrid.rotatedWidth g - 1)))
                            (List.range 0 (IslandGrid.rotatedDepth g - 1))
                in
                Expect.all
                    [ \_ -> Expect.equal (IslandGrid.rotatedWidth rectGrid) (IslandGrid.rotatedDepth (IslandGrid.rotate90 1 rectGrid))
                    , \_ -> Expect.equal (IslandGrid.rotatedWidth rectGrid) (IslandGrid.rotatedWidth four)
                    , \_ -> Expect.equal (cellsOf rectGrid) (cellsOf four)
                    ]
                    ()
        , test "toTriangles produces CCW outward normals, stud flags, seabed skirts, and matches heightAt" <|
            \_ ->
                let
                    palette =
                        World.islandPalette Archipelago.defaultMap

                    tris =
                        IslandGrid.toTriangles palette sampleIsland sampleGrid

                    validTri ( a, b, c ) =
                        let
                            geomN =
                                Vec3.normalize (Vec3.cross (Vec3.sub b.position a.position) (Vec3.sub c.position a.position))

                            isTop =
                                Vec3.getY a.normal > 0.999

                            uniformStuds =
                                a.studs == b.studs && b.studs == c.studs
                        in
                        Vec3.dot geomN a.normal
                            > 0.99
                            && uniformStuds
                            && (if isTop then
                                    a.studs == 1 || a.studs == 0

                                else
                                    a.studs == 0
                               )

                    topCentroidsMatch =
                        tris
                            |> List.filter (\( a, _, _ ) -> Vec3.getY a.normal > 0.999)
                            |> List.all
                                (\( a, b, c ) ->
                                    let
                                        cx =
                                            (Vec3.getX a.position + Vec3.getX b.position + Vec3.getX c.position) / 3

                                        cz =
                                            (Vec3.getZ a.position + Vec3.getZ b.position + Vec3.getZ c.position) / 3

                                        y =
                                            Vec3.getY a.position
                                    in
                                    abs (IslandGrid.heightAt sampleIsland sampleGrid (sampleIsland.x + cx) (sampleIsland.z + cz) - y) < 1.0e-6
                                )

                    minY =
                        tris
                            |> List.concatMap (\( a, b, c ) -> [ a, b, c ])
                            |> List.map (.position >> Vec3.getY)
                            |> List.minimum
                            |> Maybe.withDefault 0
                in
                Expect.all
                    [ \_ -> Expect.equal True (List.all validTri tris)
                    , \_ -> Expect.equal True topCentroidsMatch
                    , \_ -> Expect.atMost (IslandGrid.seabedY sampleIsland + 1.0e-6) minY
                    ]
                    ()
        , test "toBrickGrid resamples onto an even 0.70 m stud grid matching isl.radius" <|
            \_ ->
                let
                    brickGrid =
                        IslandGrid.toBrickGrid sampleIsland sampleGrid

                    span =
                        brickGrid.worldSpan * sampleIsland.radius
                in
                Expect.all
                    [ \_ -> Expect.equal 0 (modBy 2 brickGrid.width)
                    , \_ -> Expect.equal 0 (modBy 2 brickGrid.depth)
                    , \_ -> Expect.equal 0 brickGrid.rotation
                    , \_ -> Expect.within (Expect.Absolute 1.0e-9) (toFloat brickGrid.width * IslandGrid.studPitch) span
                    ]
                    ()
        , test "studTriangles emits 16 CCW outward triangles per occupied cell at 0.21 m radius and 0.14 m height" <|
            \_ ->
                let
                    palette =
                        World.islandPalette Archipelago.defaultMap

                    brickGrid =
                        IslandGrid.toBrickGrid sampleIsland sampleGrid

                    studdedCount =
                        List.concatMap
                            (\z ->
                                List.filter
                                    (\x -> IslandGrid.surfaceAt sampleIsland brickGrid x z == Just Studded)
                                    (List.range 0 (brickGrid.width - 1))
                            )
                            (List.range 0 (brickGrid.depth - 1))
                            |> List.length

                    studTris =
                        IslandGrid.studTriangles palette sampleIsland brickGrid

                    validStudTri ( a, b, c ) =
                        let
                            geomN =
                                Vec3.normalize (Vec3.cross (Vec3.sub b.position a.position) (Vec3.sub c.position a.position))
                        in
                        Vec3.dot geomN a.normal > 0.85

                    expectedTops =
                        studdedCount * 4

                    actualTops =
                        studTris
                            |> List.filter (\( a, _, _ ) -> Vec3.getY a.normal > 0.99)
                            |> List.length

                    studHeight =
                        4 * Scenery.metersPerLdu

                    maxStudY =
                        studTris
                            |> List.concatMap (\( a, b, c ) -> [ a, b, c ])
                            |> List.map (.position >> Vec3.getY)
                            |> List.maximum
                            |> Maybe.withDefault 0
                in
                Expect.all
                    [ \_ -> Expect.equal (studdedCount * 16) (List.length studTris)
                    , \_ -> Expect.greaterThan 0 studdedCount
                    , \_ -> Expect.equal expectedTops actualTops
                    , \_ -> Expect.equal True (List.all validStudTri studTris)
                    , \_ -> Expect.within (Expect.Absolute 1.0e-6) (IslandGrid.heightOfPlates sampleIsland 10 + studHeight) maxStudY
                    ]
                    ()
        , test "snapToWorldStud aligns to island-local 0.70 m studs even for off-grid island centres" <|
            \_ ->
                let
                    offGridIsland =
                        { x = 40.3, z = -25.1, radius = 20, height = 8, role = Hub }

                    brickGrid =
                        IslandGrid.toBrickGrid offGridIsland sampleGrid

                    oddSnap =
                        IslandGrid.snapToWorldStud { evenX = False, evenZ = False } offGridIsland brickGrid ( offGridIsland.x + 0.1, offGridIsland.z - 0.1 )

                    evenSnap =
                        IslandGrid.snapToWorldStud { evenX = True, evenZ = True } offGridIsland brickGrid ( offGridIsland.x + 0.1, offGridIsland.z - 0.1 )
                in
                Expect.all
                    [ \_ ->
                        case oddSnap of
                            Just s ->
                                Expect.all
                                    [ \_ -> Expect.within (Expect.Absolute 1.0e-6) (0.5 * IslandGrid.studPitch) (abs (s.x - offGridIsland.x))
                                    , \_ -> Expect.within (Expect.Absolute 1.0e-6) (0.5 * IslandGrid.studPitch) (abs (s.z - offGridIsland.z))
                                    ]
                                    ()

                            Nothing ->
                                Expect.fail "Expected oddSnap to land on island"
                    , \_ ->
                        case evenSnap of
                            Just s ->
                                Expect.all
                                    [ \_ -> Expect.within (Expect.Absolute 1.0e-6) offGridIsland.x s.x
                                    , \_ -> Expect.within (Expect.Absolute 1.0e-6) offGridIsland.z s.z
                                    ]
                                    ()

                            Nothing ->
                                Expect.fail "Expected evenSnap to land on island"
                    ]
                    ()
        , test "surfaceAt classifies single step-down edges as Sloped, outer Beach corners as Tiled, and interior flat cells as Studded" <|
            \_ ->
                let
                    steppedGrid =
                        IslandGrid.fromRows 2.0
                            [ "bbbb"
                            , "bggb"
                            , "bggb"
                            , "bbbb"
                            ]

                    nonHub =
                        { x = 0, z = 0, radius = 10, height = 8, role = HarbourIsle }

                    summitGrid =
                        IslandGrid.fromRows 2.0
                            [ "ttt"
                            , "ttt"
                            , "ttt"
                            ]
                in
                Expect.all
                    [ \_ -> Expect.equal (Just (Sloped North)) (IslandGrid.surfaceAt sampleIsland steppedGrid 1 0)
                    , \_ -> Expect.equal (Just (Sloped West)) (IslandGrid.surfaceAt sampleIsland steppedGrid 0 1)
                    , \_ -> Expect.equal (Just (Sloped East)) (IslandGrid.surfaceAt sampleIsland steppedGrid 3 1)
                    , \_ -> Expect.equal (Just (Sloped South)) (IslandGrid.surfaceAt sampleIsland steppedGrid 1 3)
                    , \_ -> Expect.equal (Just Tiled) (IslandGrid.surfaceAt sampleIsland steppedGrid 0 0)
                    , \_ -> Expect.equal (Just Studded) (IslandGrid.surfaceAt sampleIsland steppedGrid 1 1)
                    , \_ -> Expect.equal (Just Tiled) (IslandGrid.surfaceAt nonHub summitGrid 1 1)
                    , \_ -> Expect.equal (Just Studded) (IslandGrid.surfaceAt sampleIsland summitGrid 1 1)
                    ]
                    ()
        , test "toTriangles emits sloped faces with outward normals and studs=0, and isFlatFootprint rejects sloped/tiled cells" <|
            \_ ->
                let
                    palette =
                        World.islandPalette Archipelago.defaultMap

                    steppedGrid =
                        IslandGrid.fromRows 2.0
                            [ "bbbb"
                            , "bggb"
                            , "bggb"
                            , "bbbb"
                            ]

                    tris =
                        IslandGrid.toTriangles palette sampleIsland steppedGrid

                    slopeTris =
                        List.filter (\( a, _, _ ) -> Vec3.getY a.normal > 0.05 && Vec3.getY a.normal < 0.99) tris

                    tiledTopTris =
                        List.filter (\( a, _, _ ) -> Vec3.getY a.normal > 0.99 && a.studs == 0) tris

                    allSlopesZeroStuds =
                        List.all (\( a, b, c ) -> a.studs == 0 && b.studs == 0 && c.studs == 0) slopeTris

                    brickGrid =
                        IslandGrid.toBrickGrid sampleIsland steppedGrid

                    cornerX =
                        sampleIsland.x - 0.5 * toFloat brickGrid.width * IslandGrid.studPitch + 0.5 * IslandGrid.studPitch

                    cornerZ =
                        sampleIsland.z - 0.5 * toFloat brickGrid.depth * IslandGrid.studPitch + 0.5 * IslandGrid.studPitch
                in
                Expect.all
                    [ \_ -> Expect.greaterThan 0 (List.length slopeTris)
                    , \_ -> Expect.greaterThan 0 (List.length tiledTopTris)
                    , \_ -> Expect.equal True allSlopesZeroStuds
                    , \_ -> Expect.equal False (IslandGrid.isFlatFootprint sampleIsland brickGrid ( 0.3, 0.3 ) 0 ( cornerX, cornerZ ))
                    ]
                    ()
        , test "isFlatFootprint checks every interior stud cell, not only corners" <|
            \_ ->
                let
                    pittedGrid =
                        IslandGrid.fromRows 1.4
                            [ "gggggg"
                            , "gggggg"
                            , "ggssgg"
                            , "gggggg"
                            , "gggggg"
                            , "gggggg"
                            ]

                    half6x6 =
                        ( 3 * IslandGrid.studPitch, 3 * IslandGrid.studPitch )
                in
                Expect.equal False (IslandGrid.isFlatFootprint sampleIsland pittedGrid half6x6 0 ( sampleIsland.x, sampleIsland.z ))
        , test "pierPlacement snaps bearing to 90 degrees and aligns deck underside flush with shoreY" <|
            \_ ->
                let
                    brickGrid =
                        IslandGrid.toBrickGrid sampleIsland sampleGrid

                    pier =
                        IslandGrid.pierPlacement sampleIsland brickGrid 37.5
                in
                Expect.all
                    [ \_ -> Expect.within (Expect.Absolute 1.0e-9) 0 pier.bearing
                    , \_ -> Expect.within (Expect.Absolute 1.0e-9) pier.shoreY (pier.y + 48 * Scenery.metersPerLdu)
                    , \_ -> Expect.equal False (List.isEmpty pier.anchorCells)
                    ]
                    ()
        , test "slope top triangles, side cheeks, and walls all satisfy outward CCW winding invariant" <|
            \_ ->
                let
                    palette =
                        World.islandPalette Archipelago.defaultMap

                    slopeRingGrid =
                        IslandGrid.fromRows 1.0
                            [ "......"
                            , ".ssss."
                            , ".shhs."
                            , ".shhs."
                            , ".ssss."
                            , "......"
                            ]

                    tris =
                        IslandGrid.toTriangles palette sampleIsland slopeRingGrid

                    outwardWound ( pa, pb, pc ) =
                        let
                            crossVec =
                                Vec3.cross (Vec3.sub pb.position pa.position) (Vec3.sub pc.position pa.position)
                        in
                        Vec3.dot crossVec pa.normal > 0

                    slopeTopTris =
                        List.filter (\( a, _, _ ) -> Vec3.getY a.normal > 0.01 && Vec3.getY a.normal < 0.99) tris

                    -- A slope cheek is a horizontal-normal triangle whose 3 vertices span two different Y levels
                    -- and have two vertices at the same Y (forming a right-triangle cheek, not a quad wall).
                    cheekTris =
                        List.filter
                            (\( a, b, c ) ->
                                abs (Vec3.getY a.normal) < 1.0e-5 && (Vec3.getY a.position == Vec3.getY b.position || Vec3.getY b.position == Vec3.getY c.position || Vec3.getY a.position == Vec3.getY c.position)
                            )
                            tris
                in
                Expect.all
                    [ \_ -> Expect.greaterThan 0 (List.length slopeTopTris)
                    , \_ -> Expect.greaterThan 0 (List.length cheekTris)
                    , \_ -> Expect.equal True (List.all outwardWound tris)
                    ]
                    ()
        ]
