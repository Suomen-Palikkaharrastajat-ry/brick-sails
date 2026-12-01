module IslandGridTest exposing (suite)

{-| Unit tests for `Sails.IslandGrid`: plate-to-height mapping, O(1) 90°
rotation symmetry, greedy maximal rectangle merging, outward-wound cliff and
seabed wall triangles, and exact `heightAt` agreement with rendered brick tops.
-}

import Expect
import Math.Vector3 as Vec3
import Sails.Archipelago as Archipelago
import Sails.IslandGrid as IslandGrid exposing (Tier(..))
import Sails.Physics as Physics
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
                                Vec3.getY a.normal > 0.99
                        in
                        Vec3.dot geomN a.normal
                            > 0.99
                            && (if isTop then
                                    a.studs == 1 && b.studs == 1 && c.studs == 1

                                else
                                    a.studs == 0 && b.studs == 0 && c.studs == 0
                               )

                    topCentroidsMatch =
                        tris
                            |> List.filter (\( a, _, _ ) -> Vec3.getY a.normal > 0.99)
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
        ]
