module IslandGridTest exposing (suite)

{-| Unit tests for `Sails.IslandGrid`: plate-to-height mapping, O(1) 90°
rotation symmetry, greedy maximal rectangle merging, outward-wound cliff and
seabed wall triangles, and exact `heightAt` agreement with rendered brick tops.
-}

import Expect
import Math.Vector3 as Vec3
import Sails.Archipelago as Archipelago
import Sails.IslandGrid as IslandGrid exposing (SlopeDir(..), SurfaceKind(..), Tier(..))
import Sails.IslandTemplates as IslandTemplates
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
        , test "slope cheeks sit below the slope (two vertices at yBot, one at yTop)" <|
            \_ ->
                let
                    palette =
                        World.islandPalette Archipelago.defaultMap

                    -- Hill (h) on Grass (g): slopeBottomY equals Grass height, so there are no quad walls;
                    -- every horizontal-normal triangle is a slope cheek.
                    hillOnGrassGrid =
                        IslandGrid.fromRows 1.0
                            [ "gggg"
                            , "ghhg"
                            , "ghhg"
                            , "gggg"
                            ]

                    tris =
                        IslandGrid.toTriangles palette sampleIsland hillOnGrassGrid

                    grassY =
                        IslandGrid.heightOfPlates sampleIsland 6

                    horizTris =
                        List.filter
                            (\( a, b, c ) ->
                                abs (Vec3.getY a.normal)
                                    < 1.0e-5
                                    && min (Vec3.getY a.position) (min (Vec3.getY b.position) (Vec3.getY c.position))
                                    >= grassY
                                    - 1.0e-5
                            )
                            tris

                    cheekSitsBelowSlope ( a, b, c ) =
                        let
                            ys =
                                [ Vec3.getY a.position, Vec3.getY b.position, Vec3.getY c.position ]

                            minY =
                                List.minimum ys |> Maybe.withDefault 0

                            atBottomCount =
                                List.filter (\y -> abs (y - minY) < 1.0e-5) ys |> List.length
                        in
                        atBottomCount == 2
                in
                Expect.all
                    [ \_ -> Expect.greaterThan 0 (List.length horizTris)
                    , \_ -> Expect.equal True (List.all cheekSitsBelowSlope horizTris)
                    ]
                    ()
        , test "sloped coastal cells emit perpendicular walls down to seabedY" <|
            \_ ->
                let
                    palette =
                        World.islandPalette Archipelago.defaultMap

                    -- Corner Shore cell (1, 1) has North=Hill, West=Hill, South=empty, East=empty -> Sloped South.
                    -- Its East face is perpendicular to South and must still emit a wall from slopeBottomY down to seabedY.
                    cornerGrid =
                        IslandGrid.fromRows 1.0
                            [ "hhh."
                            , "hs.."
                            , "h..."
                            , "...."
                            ]

                    tris =
                        IslandGrid.toTriangles palette sampleIsland cornerGrid

                    seaY =
                        IslandGrid.seabedY sampleIsland

                    eastWallsToSeabed =
                        List.filter
                            (\( a, b, c ) ->
                                Vec3.getX a.normal
                                    > 0.99
                                    && min (Vec3.getY a.position) (min (Vec3.getY b.position) (Vec3.getY c.position))
                                    <= seaY
                                    + 1.0e-5
                            )
                            tris
                in
                Expect.greaterThan 0 (List.length eastWallsToSeabed)
        , test "every occupied cell of a HarbourIsle has upward-facing coverage and all triangles are outward-wound" <|
            \_ ->
                let
                    palette =
                        World.islandPalette Archipelago.defaultMap

                    harbourIsl =
                        { x = 0, z = 0, radius = 36, height = 8, role = HarbourIsle }

                    brickGrid =
                        IslandTemplates.gridFor harbourIsl
                            |> IslandGrid.toBrickGrid harbourIsl

                    tris =
                        IslandGrid.toTriangles palette harbourIsl brickGrid

                    outwardWound ( pa, pb, pc ) =
                        let
                            crossVec =
                                Vec3.cross (Vec3.sub pb.position pa.position) (Vec3.sub pc.position pa.position)
                        in
                        Vec3.dot crossVec pa.normal > 0

                    upTris =
                        List.filter (\( a, _, _ ) -> Vec3.getY a.normal > 0.01) tris

                    coversXZ x z ( a, b, c ) =
                        let
                            ax =
                                Vec3.getX a.position

                            az =
                                Vec3.getZ a.position

                            bx =
                                Vec3.getX b.position

                            bz =
                                Vec3.getZ b.position

                            cx =
                                Vec3.getX c.position

                            cz =
                                Vec3.getZ c.position

                            sign p1x p1z p2x p2z =
                                (x - p2x) * (p1z - p2z) - (p1x - p2x) * (z - p2z)

                            d1 =
                                sign ax az bx bz

                            d2 =
                                sign bx bz cx cz

                            d3 =
                                sign cx cz ax az

                            hasNeg =
                                d1 < -1.0e-6 || d2 < -1.0e-6 || d3 < -1.0e-6

                            hasPos =
                                d1 > 1.0e-6 || d2 > 1.0e-6 || d3 > 1.0e-6
                        in
                        not (hasNeg && hasPos)

                    rw =
                        IslandGrid.rotatedWidth brickGrid

                    rd =
                        IslandGrid.rotatedDepth brickGrid

                    span =
                        brickGrid.worldSpan * harbourIsl.radius

                    half =
                        0.5 * span

                    stepX =
                        span / toFloat rw

                    stepZ =
                        span / toFloat rd

                    missingCells =
                        List.concatMap
                            (\iz ->
                                List.filterMap
                                    (\ix ->
                                        case IslandGrid.cellAt ix iz brickGrid of
                                            Nothing ->
                                                Nothing

                                            Just _ ->
                                                let
                                                    cx =
                                                        -half + (toFloat ix + 0.5) * stepX

                                                    cz =
                                                        -half + (toFloat iz + 0.5) * stepZ
                                                in
                                                if List.any (coversXZ cx cz) upTris then
                                                    Nothing

                                                else
                                                    Just ( ix, iz )
                                    )
                                    (List.range 0 (rw - 1))
                            )
                            (List.range 0 (rd - 1))
                in
                Expect.all
                    [ \_ -> Expect.equal True (List.all outwardWound tris)
                    , \_ -> Expect.equal [] missingCells
                    ]
                    ()
        , test "horizontal rays across HarbourIsle and Skerry at mid-tier heights hit front-facing triangles without gaps" <|
            \_ ->
                let
                    palette =
                        World.islandPalette Archipelago.defaultMap

                    allCourseGaps =
                        let
                            course =
                                Archipelago.courseFor (Archipelago.generate Archipelago.defaultMap) 0

                            checkDir isl ( dx, dz ) =
                                let
                                    g =
                                        IslandTemplates.gridFor isl
                                            |> IslandGrid.toBrickGrid isl

                                    ts =
                                        IslandGrid.toTriangles palette isl g
                                            |> List.filter (\( a, _, _ ) -> Vec3.getX a.normal * dx + Vec3.getZ a.normal * dz > 0.01)

                                    proj pos =
                                        Vec3.getX pos * dz - Vec3.getZ pos * dx

                                    hitsXY u y ( a, b, c ) =
                                        let
                                            au =
                                                proj a.position

                                            ay =
                                                Vec3.getY a.position

                                            bu =
                                                proj b.position

                                            by =
                                                Vec3.getY b.position

                                            cu =
                                                proj c.position

                                            cy =
                                                Vec3.getY c.position

                                            sign p1u p1y p2u p2y =
                                                (u - p2u) * (p1y - p2y) - (p1u - p2u) * (y - p2y)

                                            d1 =
                                                sign au ay bu by

                                            d2 =
                                                sign bu by cu cy

                                            d3 =
                                                sign cu cy au ay

                                            hasNeg =
                                                d1 < -1.0e-6 || d2 < -1.0e-6 || d3 < -1.0e-6

                                            hasPos =
                                                d1 > 1.0e-6 || d2 > 1.0e-6 || d3 > 1.0e-6
                                        in
                                        not (hasNeg && hasPos)

                                    bandGaps p =
                                        let
                                            y =
                                                IslandGrid.heightOfPlates isl p

                                            us =
                                                List.map (\i -> toFloat i * 0.2) (List.range -200 200)

                                            hits =
                                                List.filter (\u -> List.any (hitsXY u y) ts) us
                                        in
                                        case ( List.head hits, List.head (List.reverse hits) ) of
                                            ( Just minU, Just maxU ) ->
                                                List.filterMap
                                                    (\u ->
                                                        if u > minU + 0.5 && u < maxU - 0.5 && not (List.any (hitsXY u y) ts) then
                                                            Just { role = isl.role, dx = dx, dz = dz, p = p, u = u }

                                                        else
                                                            Nothing
                                                    )
                                                    us
                                                    |> List.take 1

                                            _ ->
                                                []
                                in
                                List.concatMap bandGaps [ 1, 3, 5, 7 ]
                        in
                        List.filter (\isl -> isl.role == HarbourIsle || isl.role == Skerry) course.islands
                            |> List.concatMap
                                (\isl ->
                                    List.concatMap (checkDir isl)
                                        [ ( 0.707, 0.707 ), ( -0.707, 0.707 ), ( 0.707, -0.707 ), ( -0.707, -0.707 ) ]
                                )
                            |> List.take 10
                in
                Expect.equal [] allCourseGaps
        , test "surfaceAt mixes Studded and Tiled deterministically without rigid diagonal stripes and varies across islands" <|
            \_ ->
                let
                    beachGrid =
                        IslandGrid.fromRows 2.0
                            (List.repeat 16 (String.repeat 16 "b"))

                    otherIsland =
                        { sampleIsland | x = 112.3, z = 77.9 }

                    interiorCoords =
                        List.concatMap
                            (\z -> List.map (\x -> ( x, z )) (List.range 2 13))
                            (List.range 2 13)

                    surfacesFor isl =
                        List.map (\( x, z ) -> IslandGrid.surfaceAt isl beachGrid x z) interiorCoords

                    s1 =
                        surfacesFor sampleIsland

                    s2 =
                        surfacesFor otherIsland

                    studdedCount =
                        List.length (List.filter ((==) (Just Studded)) s1)

                    tiledCount =
                        List.length (List.filter ((==) (Just Tiled)) s1)

                    hasMixedDiagonal =
                        List.any
                            (\d ->
                                let
                                    ds =
                                        List.filter (\( x, z ) -> (x // 2) + (z // 2) == d) interiorCoords
                                            |> List.map (\( x, z ) -> IslandGrid.surfaceAt sampleIsland beachGrid x z)
                                in
                                List.member (Just Studded) ds && List.member (Just Tiled) ds
                            )
                            (List.range 2 10)
                in
                Expect.all
                    [ \_ -> Expect.greaterThan 15 studdedCount
                    , \_ -> Expect.greaterThan 15 tiledCount
                    , \_ -> Expect.notEqual s1 s2
                    , \_ -> Expect.equal True hasMixedDiagonal
                    ]
                    ()
        ]
