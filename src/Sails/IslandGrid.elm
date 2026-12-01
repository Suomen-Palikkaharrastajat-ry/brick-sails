module Sails.IslandGrid exposing
    ( Cell
    , Grid
    , IslandVertex
    , Rect
    , Tier(..)
    , cellAt
    , fromCells
    , fromRows
    , heightAt
    , heightOfPlates
    , mergeRects
    , rotate90
    , rotatedDepth
    , rotatedWidth
    , seabedY
    , snapBearing90
    , snapToStud
    , toTriangles
    )

{-| Compact brick height-grid geometry (`Sails.IslandGrid`) for Brick Sails
islands: stores an island's LDraw stud heightfield as an `Array (Maybe Cell)`,
rotates it in 90° increments without copying, greedily merges coplanar
same-tier top rectangles (`mergeRects`), emits merged cliff walls down to
adjacent lower shelves or the seabed (`toTriangles`), and answers O(1) ground
height queries (`heightAt`) matching the rendered brick tops.

Upward brick top faces carry `studs = 1.0` and `(0, 1, 0)` normals so
`Game.BrickLook.surfaceFragmentShader` draws LEGO studs across every terrace;
vertical cliff walls carry `studs = 0.0` so the shader draws brick courses.

-}

import Array exposing (Array)
import Game.BrickLook as BrickLook
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Sails.Physics as Physics
import Sails.Types exposing (Island)
import Sails.World exposing (IslandPalette)
import Set exposing (Set)


{-| Palette tier controlling the LDraw colour of a brick island cell.
-}
type Tier
    = Beach
    | Shore
    | Grass
    | Hill


{-| A single occupied stud column: top height in LDraw plates above base (0),
and surface palette tier.
-}
type alias Cell =
    { plates : Int
    , tier : Tier
    }


{-| Rectangular brick height-tier grid with lazy 90° rotation state (`0..3`).
-}
type alias Grid =
    { width : Int
    , depth : Int
    , worldSpan : Float
    , cells : Array (Maybe Cell)
    , rotation : Int
    }


{-| Merged coplanar top-face rectangle in rotated grid coordinates.
-}
type alias Rect =
    { x0 : Int
    , z0 : Int
    , w : Int
    , d : Int
    , plates : Int
    , tier : Tier
    }


{-| Vertex matching `Game.BrickLook.SurfaceVaryings` in island-local space.
-}
type alias IslandVertex =
    { position : Vec3
    , normal : Vec3
    , color : Vec3
    , studs : Float
    }


{-| Build a `Grid` from an explicit dimensions record and cell list.
-}
fromCells : { width : Int, depth : Int, worldSpan : Float, cells : List (Maybe Cell) } -> Grid
fromCells spec =
    { width = max 1 spec.width
    , depth = max 1 spec.depth
    , worldSpan = spec.worldSpan
    , cells = Array.fromList spec.cells
    , rotation = 0
    }


{-| Build a `Grid` from compact ASCII map rows (`.` empty, `b` Beach 2p,
`s` Shore 4p, `g` Grass 6p, `h` Hill 8p, `t` Summit Hill 10p).
-}
fromRows : Float -> List String -> Grid
fromRows worldSpan rows =
    let
        depth =
            max 1 (List.length rows)

        width =
            rows |> List.map String.length |> List.maximum |> Maybe.withDefault 1 |> max 1

        decodeChar c =
            case c of
                'b' ->
                    Just { plates = 2, tier = Beach }

                's' ->
                    Just { plates = 4, tier = Shore }

                'g' ->
                    Just { plates = 6, tier = Grass }

                'h' ->
                    Just { plates = 8, tier = Hill }

                't' ->
                    Just { plates = 10, tier = Hill }

                _ ->
                    Nothing

        padRow r =
            let
                chars =
                    String.toList r |> List.take width |> List.map decodeChar

                pad =
                    List.repeat (max 0 (width - List.length chars)) Nothing
            in
            chars ++ pad
    in
    { width = width
    , depth = depth
    , worldSpan = worldSpan
    , cells = rows |> List.concatMap padRow |> Array.fromList
    , rotation = 0
    }


{-| Rotate `grid` clockwise by `steps` 90° turns in XZ.
-}
rotate90 : Int -> Grid -> Grid
rotate90 steps grid =
    { grid | rotation = modBy 4 (grid.rotation + steps) }


{-| Grid width in studs after applying `rotation`.
-}
rotatedWidth : Grid -> Int
rotatedWidth grid =
    if modBy 2 grid.rotation == 1 then
        grid.depth

    else
        grid.width


{-| Grid depth in studs after applying `rotation`.
-}
rotatedDepth : Grid -> Int
rotatedDepth grid =
    if modBy 2 grid.rotation == 1 then
        grid.width

    else
        grid.depth


{-| Sample cell `(rx, rz)` in rotated grid coordinates in O(1).
-}
cellAt : Int -> Int -> Grid -> Maybe Cell
cellAt rx rz grid =
    let
        rw =
            rotatedWidth grid

        rd =
            rotatedDepth grid
    in
    if rx < 0 || rx >= rw || rz < 0 || rz >= rd then
        Nothing

    else
        let
            ( ox, oz ) =
                case grid.rotation of
                    1 ->
                        ( rz, grid.depth - 1 - rx )

                    2 ->
                        ( grid.width - 1 - rx, grid.depth - 1 - rz )

                    3 ->
                        ( grid.width - 1 - rz, rx )

                    _ ->
                        ( rx, rz )
        in
        Array.get (oz * grid.width + ox) grid.cells
            |> Maybe.withDefault Nothing


{-| World-space Y (metres) of `plates` above base:
exact linear mapping giving `beachHeight` at 2, `grassHeight` at 6, and
`summitHeight` (`-0.6 + 0.94 * height`) at 10.
-}
heightOfPlates : Island -> Int -> Float
heightOfPlates isl plates =
    -0.6 + (0.04 + 0.09 * toFloat plates) * isl.height


{-| Depth (m) to which coastal cliff walls descend below water.
-}
seabedY : Island -> Float
seabedY isl =
    min -1.8 (Physics.beachHeight isl - 1.5)


{-| Ground elevation (world Y, metres) at world `(worldX, worldZ)` on `isl`
for rotated `grid`. Returns `seabedY isl` outside occupied cells.
-}
heightAt : Island -> Grid -> Float -> Float -> Float
heightAt isl grid worldX worldZ =
    let
        span =
            grid.worldSpan * isl.radius

        half =
            0.5 * span

        rw =
            rotatedWidth grid

        rd =
            rotatedDepth grid

        rx =
            floor (((worldX - isl.x + half) / span) * toFloat rw)

        rz =
            floor (((worldZ - isl.z + half) / span) * toFloat rd)
    in
    case cellAt rx rz grid of
        Just cell ->
            heightOfPlates isl cell.plates

        Nothing ->
            seabedY isl


{-| Snap world `(x, z)` to the nearest occupied stud centre on `isl`, returning
the stud-aligned `(x, z)`, exact plate-top `y`, and plate height. Returns
`Nothing` if `(x, z)` falls outside occupied land.
-}
snapToStud : Island -> Grid -> ( Float, Float ) -> Maybe { x : Float, y : Float, z : Float, plates : Int }
snapToStud isl grid ( worldX, worldZ ) =
    let
        span =
            grid.worldSpan * isl.radius

        half =
            0.5 * span

        rw =
            rotatedWidth grid

        rd =
            rotatedDepth grid

        stepX =
            span / toFloat rw

        stepZ =
            span / toFloat rd

        rx =
            floor (((worldX - isl.x + half) / span) * toFloat rw)

        rz =
            floor (((worldZ - isl.z + half) / span) * toFloat rd)
    in
    case cellAt rx rz grid of
        Just cell ->
            Just
                { x = isl.x - half + (toFloat rx + 0.5) * stepX
                , y = heightOfPlates isl cell.plates
                , z = isl.z - half + (toFloat rz + 0.5) * stepZ
                , plates = cell.plates
                }

        Nothing ->
            Nothing


{-| Snap a compass bearing (degrees) to the nearest 90° orthogonal LEGO grid
rotation.
-}
snapBearing90 : Float -> Float
snapBearing90 deg =
    toFloat (round (deg / 90)) * 90


{-| Greedily merge all occupied cells of equal `(plates, tier)` into maximal
non-overlapping rectangles.
-}
mergeRects : Grid -> List Rect
mergeRects grid =
    let
        rw =
            rotatedWidth grid

        rd =
            rotatedDepth grid

        key x z =
            z * rw + x

        matches x z target visited =
            not (Set.member (key x z) visited) && cellAt x z grid == Just target

        maxWidth x0 z target visited =
            let
                go x =
                    if x < rw && matches x z target visited then
                        go (x + 1)

                    else
                        x - x0
            in
            go x0

        rowMatches x0 w z target visited =
            List.all (\dx -> matches (x0 + dx) z target visited) (List.range 0 (w - 1))

        maxDepth x0 z0 w target visited =
            let
                go z =
                    if z < rd && rowMatches x0 w z target visited then
                        go (z + 1)

                    else
                        z - z0
            in
            go z0

        markRect x0 z0 w d visited =
            List.foldl
                (\dz acc ->
                    List.foldl (\dx s -> Set.insert (key (x0 + dx) (z0 + dz)) s) acc (List.range 0 (w - 1))
                )
                visited
                (List.range 0 (d - 1))

        stepCell x z ( visited, rects ) =
            if Set.member (key x z) visited then
                ( visited, rects )

            else
                case cellAt x z grid of
                    Nothing ->
                        ( visited, rects )

                    Just target ->
                        let
                            w =
                                maxWidth x z target visited

                            d =
                                maxDepth x z w target visited

                            rect =
                                { x0 = x, z0 = z, w = w, d = d, plates = target.plates, tier = target.tier }
                        in
                        ( markRect x z w d visited, rect :: rects )

        stepRow z state =
            List.foldl (\x acc -> stepCell x z acc) state (List.range 0 (rw - 1))
    in
    List.foldl stepRow ( Set.empty, [] ) (List.range 0 (rd - 1))
        |> Tuple.second
        |> List.reverse


tierColor : IslandPalette -> Tier -> Vec3
tierColor palette tier =
    BrickLook.colour
        (case tier of
            Beach ->
                palette.beach

            Shore ->
                palette.shore

            Grass ->
                palette.grass

            Hill ->
                palette.hill
        )


{-| Convert rotated `grid` into CCW outward-wound WebGL triangles in
island-local space: greedy-merged studded top rectangles and 1D-merged vertical
cliff walls descending to lower neighboring cells or `seabedY`.
-}
toTriangles : IslandPalette -> Island -> Grid -> List ( IslandVertex, IslandVertex, IslandVertex )
toTriangles palette isl grid =
    let
        rw =
            rotatedWidth grid

        rd =
            rotatedDepth grid

        span =
            grid.worldSpan * isl.radius

        half =
            0.5 * span

        stepX =
            span / toFloat rw

        stepZ =
            span / toFloat rd

        worldX ix =
            -half + toFloat ix * stepX

        worldZ iz =
            -half + toFloat iz * stepZ

        seaY =
            seabedY isl

        topTris rect =
            let
                x0 =
                    worldX rect.x0

                x1 =
                    worldX (rect.x0 + rect.w)

                z0 =
                    worldZ rect.z0

                z1 =
                    worldZ (rect.z0 + rect.d)

                y =
                    heightOfPlates isl rect.plates

                col =
                    tierColor palette rect.tier

                n =
                    vec3 0 1 0

                v x z =
                    { position = vec3 x y z, normal = n, color = col, studs = 1 }

                p00 =
                    v x0 z0

                p01 =
                    v x0 z1

                p11 =
                    v x1 z1

                p10 =
                    v x1 z0
            in
            [ ( p00, p01, p11 ), ( p00, p11, p10 ) ]

        wallFor rx rz nx nz =
            case cellAt rx rz grid of
                Nothing ->
                    Nothing

                Just c ->
                    let
                        yTop =
                            heightOfPlates isl c.plates

                        emit yBot =
                            if yTop > yBot + 1.0e-5 then
                                Just ( c.tier, yTop, yBot )

                            else
                                Nothing
                    in
                    case cellAt nx nz grid of
                        Nothing ->
                            emit seaY

                        Just nb ->
                            if nb.plates < c.plates then
                                emit (heightOfPlates isl nb.plates)

                            else
                                Nothing

        flushRun emitFn current acc =
            case current of
                Nothing ->
                    acc

                Just ( idx0, len, spec ) ->
                    emitFn idx0 (idx0 + len) spec ++ acc

        scanRuns count specAt emitFn =
            let
                step idx ( current, acc ) =
                    case specAt idx of
                        Nothing ->
                            ( Nothing, flushRun emitFn current acc )

                        Just spec ->
                            case current of
                                Just ( start, len, prevSpec ) ->
                                    if prevSpec == spec then
                                        ( Just ( start, len + 1, prevSpec ), acc )

                                    else
                                        ( Just ( idx, 1, spec ), flushRun emitFn current acc )

                                Nothing ->
                                    ( Just ( idx, 1, spec ), acc )
            in
            List.foldl step ( Nothing, [] ) (List.range 0 (count - 1))
                |> (\( cur, acc ) -> flushRun emitFn cur acc)

        emitNorthZ z =
            scanRuns rw (\x -> wallFor x z x (z - 1)) <|
                \xStart xEnd ( tier, yTop, yBot ) ->
                    let
                        x0 =
                            worldX xStart

                        x1 =
                            worldX xEnd

                        z0 =
                            worldZ z

                        col =
                            tierColor palette tier

                        n =
                            vec3 0 0 -1

                        bl =
                            { position = vec3 x0 yBot z0, normal = n, color = col, studs = 0 }

                        br =
                            { position = vec3 x1 yBot z0, normal = n, color = col, studs = 0 }

                        tr =
                            { position = vec3 x1 yTop z0, normal = n, color = col, studs = 0 }

                        tl =
                            { position = vec3 x0 yTop z0, normal = n, color = col, studs = 0 }
                    in
                    [ ( bl, tl, tr ), ( bl, tr, br ) ]

        emitSouthZ z =
            scanRuns rw (\x -> wallFor x z x (z + 1)) <|
                \xStart xEnd ( tier, yTop, yBot ) ->
                    let
                        x0 =
                            worldX xStart

                        x1 =
                            worldX xEnd

                        z1 =
                            worldZ (z + 1)

                        col =
                            tierColor palette tier

                        n =
                            vec3 0 0 1

                        bl =
                            { position = vec3 x0 yBot z1, normal = n, color = col, studs = 0 }

                        br =
                            { position = vec3 x1 yBot z1, normal = n, color = col, studs = 0 }

                        tr =
                            { position = vec3 x1 yTop z1, normal = n, color = col, studs = 0 }

                        tl =
                            { position = vec3 x0 yTop z1, normal = n, color = col, studs = 0 }
                    in
                    [ ( bl, br, tr ), ( bl, tr, tl ) ]

        emitWestX x =
            scanRuns rd (\z -> wallFor x z (x - 1) z) <|
                \zStart zEnd ( tier, yTop, yBot ) ->
                    let
                        x0 =
                            worldX x

                        z0 =
                            worldZ zStart

                        z1 =
                            worldZ zEnd

                        col =
                            tierColor palette tier

                        n =
                            vec3 -1 0 0

                        bl =
                            { position = vec3 x0 yBot z0, normal = n, color = col, studs = 0 }

                        br =
                            { position = vec3 x0 yBot z1, normal = n, color = col, studs = 0 }

                        tr =
                            { position = vec3 x0 yTop z1, normal = n, color = col, studs = 0 }

                        tl =
                            { position = vec3 x0 yTop z0, normal = n, color = col, studs = 0 }
                    in
                    [ ( bl, br, tr ), ( bl, tr, tl ) ]

        emitEastX x =
            scanRuns rd (\z -> wallFor x z (x + 1) z) <|
                \zStart zEnd ( tier, yTop, yBot ) ->
                    let
                        x1 =
                            worldX (x + 1)

                        z0 =
                            worldZ zStart

                        z1 =
                            worldZ zEnd

                        col =
                            tierColor palette tier

                        n =
                            vec3 1 0 0

                        bl =
                            { position = vec3 x1 yBot z0, normal = n, color = col, studs = 0 }

                        br =
                            { position = vec3 x1 yBot z1, normal = n, color = col, studs = 0 }

                        tr =
                            { position = vec3 x1 yTop z1, normal = n, color = col, studs = 0 }

                        tl =
                            { position = vec3 x1 yTop z0, normal = n, color = col, studs = 0 }
                    in
                    [ ( bl, tl, tr ), ( bl, tr, br ) ]

        topTriangles =
            List.concatMap topTris (mergeRects grid)

        nsWallTris =
            List.concatMap (\z -> emitNorthZ z ++ emitSouthZ z) (List.range 0 (rd - 1))

        ewWallTris =
            List.concatMap (\x -> emitWestX x ++ emitEastX x) (List.range 0 (rw - 1))
    in
    topTriangles ++ nsWallTris ++ ewWallTris
