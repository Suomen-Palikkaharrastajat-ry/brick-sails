module Sails.IslandGrid exposing
    ( Cell
    , Grid
    , IslandVertex
    , PierPlacement
    , Rect
    , SlopeDir(..)
    , SurfaceKind(..)
    , Tier(..)
    , brickHeightAt
    , cellAt
    , fromCells
    , fromRows
    , heightAt
    , heightOfPlates
    , isFlatFootprint
    , isStuddedAtWorld
    , mergeRects
    , pierPlacement
    , plateHeight
    , rotate90
    , rotatedDepth
    , rotatedWidth
    , seabedY
    , snapBearing90
    , snapToStud
    , snapToWorldStud
    , studPitch
    , studTriangles
    , studTrianglesWithPiers
    , surfaceAt
    , surfaceAtWorld
    , toBrickGrid
    , toTriangles
    , toTrianglesWithPiers
    )

{-| Compact brick height-grid geometry (`Sails.IslandGrid`) for Brick Sails
islands: stores an island's LDraw stud heightfield as an `Array (Maybe Cell)`,
resamples templates onto an even-dimensioned `0.70 m` (`studPitch`) stud grid
centred on `(isl.x, isl.z)` (`toBrickGrid`), rotates it in 90° increments
without copying, greedily merges coplanar same-tier top rectangles
(`mergeRects`), emits merged cliff walls down to adjacent lower shelves or the
seabed (`toTriangles`), builds real 3D 6-sided cylindrical studs
(`studTriangles`), and answers O(1) ground height queries (`heightAt`) matching
the rendered brick tops.
-}

import Array exposing (Array)
import Bitwise
import Game.BrickLook as BrickLook
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Sails.Physics as Physics
import Sails.Scenery as Scenery
import Sails.Types exposing (Island, IslandRole(..))
import Sails.World exposing (IslandPalette)
import Set exposing (Set)


{-| Palette tier controlling the LDraw colour of a brick island cell.
-}
type Tier
    = Beach
    | Shore
    | Grass
    | Hill


{-| Cardinal direction in which a sloped edge cell descends.
-}
type SlopeDir
    = North
    | South
    | West
    | East


{-| Surface detail classification for an occupied island cell:

  - `Studded`: flat plate top with real 3D cylindrical studs (`studs = 1.0`)
  - `Tiled`: smooth LEGO tile top (`studs = 0.0`, no 3D studs)
  - `Sloped SlopeDir`: 3D sloped wedge descending toward `SlopeDir` (`studs = 0.0`)

-}
type SurfaceKind
    = Studded
    | Tiled
    | Sloped SlopeDir


{-| Stud-aligned pier placement on an island's shoreline: `x, y, z` is the
LDraw pier origin (underside of `deckPlates` at `y + 48 * metersPerLdu` sits
flush on `shoreY`), `bearing` is snapped to 90°, `(shoreX, shoreZ, shoreY)` is
the outermost shore stud centre, and `anchorCells` are the grid cells under
the pier's shore connection (kept studded).
-}
type alias PierPlacement =
    { x : Float
    , y : Float
    , z : Float
    , bearing : Float
    , shoreX : Float
    , shoreZ : Float
    , shoreY : Float
    , anchorCells : List ( Int, Int )
    }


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
    if grid.rotation == 1 || grid.rotation == 3 then
        grid.depth

    else
        grid.width


{-| Grid depth in studs after applying `rotation`.
-}
rotatedDepth : Grid -> Int
rotatedDepth grid =
    if grid.rotation == 1 || grid.rotation == 3 then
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


{-| World-space distance between LEGO studs on the raised-baseplate island
grid (`20 LDU * 0.035 m/LDU = 0.70 m`).
-}
studPitch : Float
studPitch =
    20 * Scenery.metersPerLdu


{-| World-space height of one LEGO plate (`8 LDU * 0.035 m/LDU = 0.28 m`).
-}
plateHeight : Float
plateHeight =
    8 * Scenery.metersPerLdu


{-| Resample a template `Grid` onto an even-dimensioned `0.70 m` (`studPitch`)
brick grid centred on `(isl.x, isl.z)` whose `worldSpan` matches `isl.radius`
(`(toFloat n * studPitch) / isl.radius`), baking in any `rotation`.
-}
toBrickGrid : Island -> Grid -> Grid
toBrickGrid isl grid =
    let
        safeRadius =
            max 1.0e-3 isl.radius

        targetSpan =
            grid.worldSpan * safeRadius

        n =
            max 2 (2 * round (targetSpan / (2 * studPitch)))

        rw =
            rotatedWidth grid

        rd =
            rotatedDepth grid

        sampleCell ix iz =
            let
                lx =
                    (toFloat ix + 0.5 - 0.5 * toFloat n) * studPitch

                lz =
                    (toFloat iz + 0.5 - 0.5 * toFloat n) * studPitch

                rx =
                    floor (((lx + 0.5 * targetSpan) / targetSpan) * toFloat rw)

                rz =
                    floor (((lz + 0.5 * targetSpan) / targetSpan) * toFloat rd)
            in
            cellAt rx rz grid

        cells =
            Array.initialize (n * n)
                (\idx ->
                    let
                        iz =
                            idx // n

                        ix =
                            idx - iz * n
                    in
                    sampleCell ix iz
                )
    in
    { width = n
    , depth = n
    , worldSpan = (toFloat n * studPitch) / safeRadius
    , cells = cells
    , rotation = 0
    }


cellAtWorld : Island -> Grid -> Float -> Float -> Maybe Cell
cellAtWorld isl grid worldX worldZ =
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
    cellAt rx rz grid


{-| Ground elevation (world Y, metres) at world `(worldX, worldZ)` on `isl`
for rotated `grid`. Returns `seabedY isl` outside occupied cells.
-}
heightAt : Island -> Grid -> Float -> Float -> Float
heightAt isl grid worldX worldZ =
    case cellAtWorld isl grid worldX worldZ of
        Just cell ->
            heightOfPlates isl cell.plates

        Nothing ->
            seabedY isl


{-| O(1) ground elevation (world Y, metres) at world `(worldX, worldZ)` on `isl`
matching `heightAt isl (toBrickGrid isl grid) worldX worldZ` without allocating
the resampled `Grid`.
-}
brickHeightAt : Island -> Grid -> Float -> Float -> Float
brickHeightAt isl grid worldX worldZ =
    let
        safeRadius =
            max 1.0e-3 isl.radius

        targetSpan =
            grid.worldSpan * safeRadius

        n =
            max 2 (2 * round (targetSpan / (2 * studPitch)))

        halfN =
            n // 2

        ix =
            floor ((worldX - isl.x) / studPitch) + halfN

        iz =
            floor ((worldZ - isl.z) / studPitch) + halfN
    in
    if ix < 0 || ix >= n || iz < 0 || iz >= n then
        seabedY isl

    else
        let
            lx =
                (toFloat (ix - halfN) + 0.5) * studPitch

            lz =
                (toFloat (iz - halfN) + 0.5) * studPitch

            rx =
                floor (((lx + 0.5 * targetSpan) / targetSpan) * toFloat (rotatedWidth grid))

            rz =
                floor (((lz + 0.5 * targetSpan) / targetSpan) * toFloat (rotatedDepth grid))
        in
        case cellAt rx rz grid of
            Just cell ->
                heightOfPlates isl cell.plates

            Nothing ->
                seabedY isl


{-| Snap world `(x, z)` to the `0.70 m` (`studPitch`) raised-baseplate LEGO stud
grid centred on `(isl.x, isl.z)`: even-stud-width axes (`evenX` / `evenZ`)
snap to stud seams (`isl.x + k * studPitch`), while odd-stud-width axes snap to
stud centres (`isl.x + (k + 0.5) * studPitch`). Returns `Nothing` if the
snapped point falls outside occupied land.
-}
snapToWorldStud : { evenX : Bool, evenZ : Bool } -> Island -> Grid -> ( Float, Float ) -> Maybe { x : Float, y : Float, z : Float }
snapToWorldStud { evenX, evenZ } isl grid ( worldX, worldZ ) =
    let
        snapAxis origin isEven v =
            let
                local =
                    v - origin
            in
            origin
                + (if isEven then
                    toFloat (round (local / studPitch)) * studPitch

                   else
                    (toFloat (round (local / studPitch - 0.5)) + 0.5) * studPitch
                  )

        x =
            snapAxis isl.x evenX worldX

        z =
            snapAxis isl.z evenZ worldZ
    in
    cellAtWorld isl grid x z
        |> Maybe.map
            (\cell ->
                { x = x
                , y = heightOfPlates isl cell.plates
                , z = z
                }
            )


surfaceHash : Island -> Int -> Int -> Int
surfaceHash isl bx bz =
    let
        seed =
            Bitwise.and
                (round (isl.x * 13) * 738560 + round (isl.z * 17) * 193496 + round (isl.radius * 7) * 834927)
                0x00FFFFFF

        h0 =
            Bitwise.xor (bx * 374761 + bz * 668265) seed

        h1 =
            Bitwise.xor h0 (Bitwise.shiftRightZfBy 13 h0)

        h2 =
            Bitwise.and h1 0xFFFF * 265443 + Bitwise.shiftRightZfBy 16 h1 * 159733

        h3 =
            Bitwise.xor h2 (Bitwise.shiftRightZfBy 11 h2)
    in
    modBy 16 (Bitwise.and h3 0x7FFFFFFF)


surfaceAtCell : Set ( Int, Int ) -> Island -> Grid -> Int -> Int -> Maybe SurfaceKind
surfaceAtCell pierAnchors isl grid rx rz =
    case cellAt rx rz grid of
        Nothing ->
            Nothing

        Just cell ->
            if Set.member ( rx, rz ) pierAnchors then
                Just Studded

            else
                let
                    nbN =
                        cellAt rx (rz - 1) grid

                    nbS =
                        cellAt rx (rz + 1) grid

                    nbW =
                        cellAt (rx - 1) rz grid

                    nbE =
                        cellAt (rx + 1) rz grid

                    isNothing maybeNb =
                        case maybeNb of
                            Nothing ->
                                True

                            Just _ ->
                                False

                    isNotNothing maybeNb =
                        case maybeNb of
                            Nothing ->
                                False

                            Just _ ->
                                True

                    isLowerOrEmpty maybeNb =
                        case maybeNb of
                            Nothing ->
                                True

                            Just nb ->
                                nb.plates < cell.plates

                    lN =
                        isLowerOrEmpty nbN

                    lS =
                        isLowerOrEmpty nbS

                    lW =
                        isLowerOrEmpty nbW

                    lE =
                        isLowerOrEmpty nbE

                    lowerCount =
                        (if lN then
                            1

                         else
                            0
                        )
                            + (if lS then
                                1

                               else
                                0
                              )
                            + (if lW then
                                1

                               else
                                0
                              )
                            + (if lE then
                                1

                               else
                                0
                              )

                    flatSurface () =
                        let
                            hasEmptyNeighbor =
                                isNothing nbN || isNothing nbS || isNothing nbW || isNothing nbE

                            hasLowerNeighbor =
                                lowerCount > 0

                            patchHash =
                                surfaceHash isl (rx // 2) (rz // 2)

                            tileHash =
                                surfaceHash isl ((rx + modBy 2 rz) // 2) rz

                            accentScore =
                                if patchHash == 8 || patchHash == 3 || patchHash == 6 then
                                    if modBy 2 tileHash == 0 then
                                        patchHash - 1

                                    else
                                        patchHash + 1

                                else
                                    patchHash
                        in
                        if cell.tier == Beach then
                            if hasEmptyNeighbor || accentScore < 9 then
                                Just Tiled

                            else
                                Just Studded

                        else if cell.tier == Shore then
                            if hasLowerNeighbor || accentScore < 3 then
                                Just Tiled

                            else
                                Just Studded

                        else if cell.tier == Hill && isl.role /= Hub then
                            if cell.plates >= 10 || (cell.plates >= 8 && accentScore < 7) then
                                Just Tiled

                            else
                                Just Studded

                        else
                            Just Studded

                    slopeDrop maybeNb =
                        case maybeNb of
                            Nothing ->
                                cell.plates

                            Just nb ->
                                cell.plates - nb.plates

                    canSlope singleOrCorner maybeNb =
                        let
                            drop =
                                slopeDrop maybeNb
                        in
                        case cell.tier of
                            Beach ->
                                if singleOrCorner then
                                    drop <= 3

                                else
                                    isNotNothing maybeNb && drop <= 3

                            Shore ->
                                drop <= 4

                            Hill ->
                                isNotNothing maybeNb && drop <= 4

                            Grass ->
                                singleOrCorner && isNotNothing maybeNb && drop <= 3
                in
                if lowerCount == 1 then
                    let
                        ( dir, maybeNb ) =
                            if lN then
                                ( North, nbN )

                            else if lS then
                                ( South, nbS )

                            else if lW then
                                ( West, nbW )

                            else
                                ( East, nbE )
                    in
                    if canSlope True maybeNb then
                        Just (Sloped dir)

                    else
                        flatSurface ()

                else if lowerCount == 2 then
                    let
                        ( dir1, nb1, nb2 ) =
                            if lN then
                                if lS then
                                    ( North, nbN, nbS )

                                else if lW then
                                    ( North, nbN, nbW )

                                else
                                    ( North, nbN, nbE )

                            else if lS then
                                if lW then
                                    ( South, nbS, nbW )

                                else
                                    ( South, nbS, nbE )

                            else
                                ( West, nbW, nbE )
                    in
                    if slopeDrop nb1 == slopeDrop nb2 && canSlope False nb1 then
                        Just (Sloped dir1)

                    else
                        flatSurface ()

                else
                    flatSurface ()


{-| Surface detail classification (`Studded`, `Tiled`, or `Sloped SlopeDir`)
at rotated grid cell `(rx, rz)`.
-}
surfaceAt : Island -> Grid -> Int -> Int -> Maybe SurfaceKind
surfaceAt =
    surfaceAtCell Set.empty


{-| Surface detail classification at world `(worldX, worldZ)` on `isl`.
-}
surfaceAtWorld : Island -> Grid -> Float -> Float -> Maybe SurfaceKind
surfaceAtWorld isl grid worldX worldZ =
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
    surfaceAt isl grid rx rz


{-| Whether world `(x, z)` sits on a flat studded (`Studded`) cell.
-}
isStuddedAtWorld : Island -> Grid -> ( Float, Float ) -> Bool
isStuddedAtWorld isl grid ( x, z ) =
    surfaceAtWorld isl grid x z == Just Studded


{-| Snap a pier at `rawBearing` on `isl` (using its `toBrickGrid` `grid`) to
the nearest 90° cardinal direction and the outermost occupied shoreline cell's
`0.70 m` stud grid, aligning the underside of `Scenery.pier`'s `deckPlates`
(`48 * metersPerLdu`) flush with the shore cell's top.
-}
pierPlacement : Island -> Grid -> Float -> PierPlacement
pierPlacement isl grid rawBearing =
    let
        bearing =
            snapBearing90 rawBearing

        quarterTurns =
            modBy 4 (round (bearing / 90))

        rw =
            rotatedWidth grid

        rd =
            rotatedDepth grid

        span =
            grid.worldSpan * isl.radius

        stepX =
            span / toFloat rw

        stepZ =
            span / toFloat rd

        halfX =
            rw // 2

        halfZ =
            rd // 2

        maxK =
            max halfX halfZ - 1

        cellsAtK k =
            case quarterTurns of
                0 ->
                    -- South (+Z)
                    let
                        iz =
                            halfZ + k
                    in
                    ( [ ( halfX - 1, iz ), ( halfX, iz ) ]
                    , List.map (\dx -> ( halfX + dx, iz )) [ -2, -1, 0, 1 ]
                    )

                1 ->
                    -- East (+X)
                    let
                        ix =
                            halfX + k
                    in
                    ( [ ( ix, halfZ - 1 ), ( ix, halfZ ) ]
                    , List.map (\dz -> ( ix, halfZ + dz )) [ -2, -1, 0, 1 ]
                    )

                2 ->
                    -- North (-Z)
                    let
                        iz =
                            halfZ - 1 - k
                    in
                    ( [ ( halfX - 1, iz ), ( halfX, iz ) ]
                    , List.map (\dx -> ( halfX + dx, iz )) [ -2, -1, 0, 1 ]
                    )

                _ ->
                    -- West (-X)
                    let
                        ix =
                            halfX - 1 - k
                    in
                    ( [ ( ix, halfZ - 1 ), ( ix, halfZ ) ]
                    , List.map (\dz -> ( ix, halfZ + dz )) [ -2, -1, 0, 1 ]
                    )

        isOccupied ( ix, iz ) =
            cellAt ix iz grid /= Nothing

        kOut =
            List.range 0 (max 0 maxK)
                |> List.filter (\k -> List.any isOccupied (Tuple.first (cellsAtK k)))
                |> List.maximum
                |> Maybe.withDefault 0

        ( midCells, anchorCells ) =
            cellsAtK kOut

        shorePlates =
            midCells
                |> List.filterMap (\( ix, iz ) -> cellAt ix iz grid |> Maybe.map .plates)
                |> List.maximum
                |> Maybe.withDefault 2

        shoreY =
            heightOfPlates isl shorePlates

        ( dirX, dirZ, stepAlong ) =
            case quarterTurns of
                0 ->
                    ( 0, 1, stepZ )

                1 ->
                    ( 1, 0, stepX )

                2 ->
                    ( 0, -1, stepZ )

                _ ->
                    ( -1, 0, stepX )

        innerDist =
            toFloat kOut * stepAlong

        shoreDist =
            (toFloat kOut + 0.5) * stepAlong

        deckOffset =
            48 * Scenery.metersPerLdu
    in
    { x = isl.x + dirX * innerDist
    , y = shoreY - deckOffset
    , z = isl.z + dirZ * innerDist
    , bearing = bearing
    , shoreX = isl.x + dirX * shoreDist
    , shoreZ = isl.z + dirZ * shoreDist
    , shoreY = shoreY
    , anchorCells = anchorCells
    }


pierAnchorSet : Island -> Grid -> List Float -> Set ( Int, Int )
pierAnchorSet isl grid bearings =
    bearings
        |> List.concatMap (\b -> (pierPlacement isl grid b).anchorCells)
        |> Set.fromList


{-| Whether a building footprint `(halfW, halfD)` (unrotated, in metres) at
world `(x, z)` with 90°-snapped `bearing` rests on a single flat studded
terrace: every stud cell inside the footprint is `Studded` and shares the exact
same plate height.
-}
isFlatFootprint : Island -> Grid -> ( Float, Float ) -> Float -> ( Float, Float ) -> Bool
isFlatFootprint isl grid ( halfW, halfD ) bearing ( x, z ) =
    let
        quarterTurns =
            modBy 4 (round (bearing / 90))

        ( halfX, halfZ ) =
            if modBy 2 quarterTurns == 1 then
                ( halfD, halfW )

            else
                ( halfW, halfD )

        studsX =
            max 1 (round (2 * halfX / studPitch))

        studsZ =
            max 1 (round (2 * halfZ / studPitch))

        offset i count =
            (toFloat i - 0.5 * toFloat (count - 1)) * studPitch

        samplePoints =
            List.range 0 (studsX - 1)
                |> List.concatMap
                    (\ix ->
                        let
                            px =
                                x + offset ix studsX
                        in
                        List.map (\iz -> ( px, z + offset iz studsZ )) (List.range 0 (studsZ - 1))
                    )

        checkAll refPlates pts =
            case pts of
                [] ->
                    True

                ( px, pz ) :: rest ->
                    case ( cellAtWorld isl grid px pz, surfaceAtWorld isl grid px pz ) of
                        ( Just c, Just Studded ) ->
                            case refPlates of
                                Nothing ->
                                    checkAll (Just c.plates) rest

                                Just p ->
                                    c.plates == p && checkAll refPlates rest

                        _ ->
                            False
    in
    checkAll Nothing samplePoints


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
greedyMerge : Int -> Int -> (Int -> Int -> Maybe a) -> List { x0 : Int, z0 : Int, w : Int, d : Int, value : a }
greedyMerge rw rd getValue =
    let
        isVisited x z vis =
            Array.get (z * rw + x) vis |> Maybe.withDefault True

        matches x z target vis =
            not (isVisited x z vis) && getValue x z == Just target

        maxWidth x0 z target vis =
            let
                go x =
                    if x < rw && matches x z target vis then
                        go (x + 1)

                    else
                        x - x0
            in
            go x0

        rowMatches x0 w z target vis =
            let
                go dx =
                    if dx >= w then
                        True

                    else if matches (x0 + dx) z target vis then
                        go (dx + 1)

                    else
                        False
            in
            go 0

        maxDepth x0 z0 w target vis =
            let
                go z =
                    if z < rd && rowMatches x0 w z target vis then
                        go (z + 1)

                    else
                        z - z0
            in
            go z0

        markRow x0 w z vis =
            let
                base =
                    z * rw + x0

                go dx v =
                    if dx >= w then
                        v

                    else
                        go (dx + 1) (Array.set (base + dx) True v)
            in
            go 0 vis

        markRect x0 z0 w d vis =
            let
                go dz v =
                    if dz >= d then
                        v

                    else
                        go (dz + 1) (markRow x0 w (z0 + dz) v)
            in
            go 0 vis

        step x z vis rects =
            if z >= rd then
                List.reverse rects

            else if x >= rw then
                step 0 (z + 1) vis rects

            else if isVisited x z vis then
                step (x + 1) z vis rects

            else
                case getValue x z of
                    Nothing ->
                        step (x + 1) z vis rects

                    Just target ->
                        let
                            w =
                                maxWidth x z target vis

                            d =
                                maxDepth x z w target vis
                        in
                        step (x + w) z (markRect x z w d vis) ({ x0 = x, z0 = z, w = w, d = d, value = target } :: rects)
    in
    step 0 0 (Array.repeat (rw * rd) False) []


mergeRects : Grid -> List Rect
mergeRects grid =
    greedyMerge (rotatedWidth grid) (rotatedDepth grid) (\x z -> cellAt x z grid)
        |> List.map
            (\r ->
                { x0 = r.x0
                , z0 = r.z0
                , w = r.w
                , d = r.d
                , plates = r.value.plates
                , tier = r.value.tier
                }
            )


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
island-local space: greedy-merged studded/tiled top rectangles, 3D sloped
wedges with triangular side cheeks, and 1D-merged vertical cliff walls
descending to lower neighboring cells or `seabedY`.
-}
toTriangles : IslandPalette -> Island -> Grid -> List ( IslandVertex, IslandVertex, IslandVertex )
toTriangles =
    toTrianglesWithPiers []


{-| Like `toTriangles`, keeping shore cells under piers at `pierBearings`
studded (`Studded`) so dock connections sit flush on real studs.
-}
toTrianglesWithPiers : List Float -> IslandPalette -> Island -> Grid -> List ( IslandVertex, IslandVertex, IslandVertex )
toTrianglesWithPiers pierBearings palette isl grid =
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

        pierAnchors =
            pierAnchorSet isl grid pierBearings

        surfaceArray =
            Array.initialize (rw * rd)
                (\idx ->
                    let
                        z =
                            idx // rw

                        x =
                            idx - z * rw
                    in
                    surfaceAtCell pierAnchors isl grid x z
                )

        surfaceOf x z =
            if x < 0 || x >= rw || z < 0 || z >= rd then
                Nothing

            else
                Array.get (z * rw + x) surfaceArray
                    |> Maybe.withDefault Nothing

        flatTarget x z =
            case ( cellAt x z grid, surfaceOf x z ) of
                ( Just c, Just Studded ) ->
                    Just ( c.plates, c.tier, False )

                ( Just c, Just Tiled ) ->
                    Just ( c.plates, c.tier, True )

                _ ->
                    Nothing

        splitAxis start len maxLen =
            if len <= maxLen then
                [ ( start, len ) ]

            else
                ( start, maxLen ) :: splitAxis (start + maxLen) (len - maxLen) maxLen

        splitFlatRect ( rect, isTiled ) =
            splitAxis rect.x0 rect.w 8
                |> List.concatMap
                    (\( sx, sw ) ->
                        splitAxis rect.z0 rect.d 8
                            |> List.map (\( sz, sd ) -> ( { rect | x0 = sx, z0 = sz, w = sw, d = sd }, isTiled ))
                    )

        mergeFlatRects =
            greedyMerge rw rd flatTarget
                |> List.concatMap
                    (\r ->
                        let
                            ( plates, tier, isTiled ) =
                                r.value
                        in
                        splitFlatRect ( { x0 = r.x0, z0 = r.z0, w = r.w, d = r.d, plates = plates, tier = tier }, isTiled )
                    )

        topTris ( rect, isTiled ) =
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

                studFlag =
                    if isTiled then
                        0

                    else
                        1

                v x z =
                    { position = vec3 x y z, normal = n, color = col, studs = studFlag }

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

        slopeBottomY dir rx rz =
            let
                ( nx, nz ) =
                    case dir of
                        North ->
                            ( rx, rz - 1 )

                        South ->
                            ( rx, rz + 1 )

                        West ->
                            ( rx - 1, rz )

                        East ->
                            ( rx + 1, rz )
            in
            case cellAt nx nz grid of
                Just nb ->
                    heightOfPlates isl nb.plates

                Nothing ->
                    max seaY (heightOfPlates isl 0)

        emitSlopeRun xStart xEnd zStart zEnd { dir, tier, yTop, yBot } =
            let
                x0 =
                    worldX xStart

                x1 =
                    worldX xEnd

                z0 =
                    worldZ zStart

                z1 =
                    worldZ zEnd

                dy =
                    yTop - yBot

                col =
                    tierColor palette tier

                slopeSpec =
                    case dir of
                        South ->
                            { y00 = yTop
                            , y01 = yBot
                            , y11 = yBot
                            , y10 = yTop
                            , normal = Vec3.normalize (vec3 0 stepZ dy)
                            }

                        North ->
                            { y00 = yBot
                            , y01 = yTop
                            , y11 = yTop
                            , y10 = yBot
                            , normal = Vec3.normalize (vec3 0 stepZ -dy)
                            }

                        East ->
                            { y00 = yTop
                            , y01 = yTop
                            , y11 = yBot
                            , y10 = yBot
                            , normal = Vec3.normalize (vec3 dy stepX 0)
                            }

                        West ->
                            { y00 = yBot
                            , y01 = yBot
                            , y11 = yTop
                            , y10 = yTop
                            , normal = Vec3.normalize (vec3 -dy stepX 0)
                            }

                sv x y z =
                    { position = vec3 x y z, normal = slopeSpec.normal, color = col, studs = 0 }

                p00 =
                    sv x0 slopeSpec.y00 z0

                p01 =
                    sv x0 slopeSpec.y01 z1

                p11 =
                    sv x1 slopeSpec.y11 z1

                p10 =
                    sv x1 slopeSpec.y10 z0

                sameSlope nx nz =
                    surfaceOf nx nz
                        == Just (Sloped dir)
                        && abs (slopeBottomY dir nx nz - yBot)
                        < 1.0e-5
                        && (cellAt nx nz grid
                                |> Maybe.map (\nc -> abs (heightOfPlates isl nc.plates - yTop) < 1.0e-5)
                                |> Maybe.withDefault False
                           )

                cheekTri nx nz nVec pa pb pc =
                    if sameSlope nx nz then
                        []

                    else
                        let
                            cv p =
                                { position = p, normal = nVec, color = col, studs = 0 }
                        in
                        [ ( cv pa, cv pb, cv pc ) ]

                neighborEdgeLowY nx nz =
                    case cellAt nx nz grid of
                        Nothing ->
                            seaY

                        Just nc ->
                            let
                                ncTop =
                                    heightOfPlates isl nc.plates
                            in
                            case surfaceOf nx nz of
                                Just (Sloped cDir) ->
                                    let
                                        pointsTowardSlope =
                                            case cDir of
                                                East ->
                                                    nx < xStart

                                                West ->
                                                    nx >= xEnd

                                                South ->
                                                    nz < zStart

                                                North ->
                                                    nz >= zEnd
                                    in
                                    if cDir == dir || pointsTowardSlope then
                                        slopeBottomY cDir nx nz

                                    else
                                        ncTop

                                _ ->
                                    ncTop

                upperCheekTri nx nz nVec pHigh pLowTop pLowBot =
                    let
                        yLow =
                            min yTop (neighborEdgeLowY nx nz)
                    in
                    if yLow > yBot + 1.0e-5 then
                        case cellAt nx nz grid of
                            Just nc ->
                                let
                                    cc =
                                        tierColor palette nc.tier

                                    cv p =
                                        { position = p, normal = nVec, color = cc, studs = 0 }
                                in
                                [ ( cv pHigh, cv (pLowTop yLow), cv (pLowBot yLow) ) ]

                            Nothing ->
                                []

                    else
                        []

                cheeks =
                    case dir of
                        South ->
                            cheekTri (xStart - 1) zStart (vec3 -1 0 0) (vec3 x0 yTop z0) (vec3 x0 yBot z0) (vec3 x0 yBot z1)
                                ++ cheekTri xEnd zStart (vec3 1 0 0) (vec3 x1 yTop z0) (vec3 x1 yBot z1) (vec3 x1 yBot z0)
                                ++ upperCheekTri (xStart - 1) zStart (vec3 1 0 0) (vec3 x0 yTop z0) (\yLow -> vec3 x0 yLow z1) (\_ -> vec3 x0 yBot z1)
                                ++ upperCheekTri xEnd zStart (vec3 -1 0 0) (vec3 x1 yTop z0) (\_ -> vec3 x1 yBot z1) (\yLow -> vec3 x1 yLow z1)

                        North ->
                            cheekTri (xStart - 1) zStart (vec3 -1 0 0) (vec3 x0 yTop z1) (vec3 x0 yBot z0) (vec3 x0 yBot z1)
                                ++ cheekTri xEnd zStart (vec3 1 0 0) (vec3 x1 yTop z1) (vec3 x1 yBot z1) (vec3 x1 yBot z0)
                                ++ upperCheekTri (xStart - 1) zStart (vec3 1 0 0) (vec3 x0 yTop z1) (\_ -> vec3 x0 yBot z0) (\yLow -> vec3 x0 yLow z0)
                                ++ upperCheekTri xEnd zStart (vec3 -1 0 0) (vec3 x1 yTop z1) (\yLow -> vec3 x1 yLow z0) (\_ -> vec3 x1 yBot z0)

                        East ->
                            cheekTri xStart (zStart - 1) (vec3 0 0 -1) (vec3 x0 yTop z0) (vec3 x1 yBot z0) (vec3 x0 yBot z0)
                                ++ cheekTri xStart zEnd (vec3 0 0 1) (vec3 x0 yTop z1) (vec3 x0 yBot z1) (vec3 x1 yBot z1)
                                ++ upperCheekTri xStart (zStart - 1) (vec3 0 0 1) (vec3 x0 yTop z0) (\_ -> vec3 x1 yBot z0) (\yLow -> vec3 x1 yLow z0)
                                ++ upperCheekTri xStart zEnd (vec3 0 0 -1) (vec3 x0 yTop z1) (\yLow -> vec3 x1 yLow z1) (\_ -> vec3 x1 yBot z1)

                        West ->
                            cheekTri xStart (zStart - 1) (vec3 0 0 -1) (vec3 x1 yTop z0) (vec3 x1 yBot z0) (vec3 x0 yBot z0)
                                ++ cheekTri xStart zEnd (vec3 0 0 1) (vec3 x1 yTop z1) (vec3 x0 yBot z1) (vec3 x1 yBot z1)
                                ++ upperCheekTri xStart (zStart - 1) (vec3 0 0 1) (vec3 x1 yTop z0) (\yLow -> vec3 x0 yLow z0) (\_ -> vec3 x0 yBot z0)
                                ++ upperCheekTri xStart zEnd (vec3 0 0 -1) (vec3 x1 yTop z1) (\_ -> vec3 x0 yBot z1) (\yLow -> vec3 x0 yLow z1)
            in
            ( p00, p01, p11 ) :: ( p00, p11, p10 ) :: cheeks

        slopeSpecNS rz rx =
            case ( cellAt rx rz grid, surfaceOf rx rz ) of
                ( Just c, Just (Sloped dir) ) ->
                    if dir == South || dir == North then
                        Just { dir = dir, tier = c.tier, yTop = heightOfPlates isl c.plates, yBot = slopeBottomY dir rx rz }

                    else
                        Nothing

                _ ->
                    Nothing

        slopeSpecEW rx rz =
            case ( cellAt rx rz grid, surfaceOf rx rz ) of
                ( Just c, Just (Sloped dir) ) ->
                    if dir == East || dir == West then
                        Just { dir = dir, tier = c.tier, yTop = heightOfPlates isl c.plates, yBot = slopeBottomY dir rx rz }

                    else
                        Nothing

                _ ->
                    Nothing

        wallFor rx rz nx nz =
            case cellAt rx rz grid of
                Nothing ->
                    Nothing

                Just c ->
                    let
                        yTop =
                            case surfaceOf rx rz of
                                Just (Sloped dir) ->
                                    let
                                        isUpDir =
                                            case dir of
                                                North ->
                                                    nz > rz

                                                South ->
                                                    nz < rz

                                                West ->
                                                    nx > rx

                                                East ->
                                                    nx < rx
                                    in
                                    if isUpDir then
                                        heightOfPlates isl c.plates

                                    else
                                        slopeBottomY dir rx rz

                                _ ->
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
            List.concatMap topTris mergeFlatRects

        slopeTriangles =
            List.concatMap (\z -> scanRuns rw (slopeSpecNS z) (\xStart xEnd spec -> emitSlopeRun xStart xEnd z (z + 1) spec)) (List.range 0 (rd - 1))
                ++ List.concatMap (\x -> scanRuns rd (slopeSpecEW x) (\zStart zEnd spec -> emitSlopeRun x (x + 1) zStart zEnd spec)) (List.range 0 (rw - 1))

        nsWallTris =
            List.concatMap (\z -> emitNorthZ z ++ emitSouthZ z) (List.range 0 (rd - 1))

        ewWallTris =
            List.concatMap (\x -> emitWestX x ++ emitEastX x) (List.range 0 (rw - 1))
    in
    topTriangles ++ slopeTriangles ++ nsWallTris ++ ewWallTris


{-| Generate real 3D 6-sided cylindrical LEGO studs (`6 LDU` radius = `0.21 m`,
`4 LDU` height = `0.14 m`, 16 triangles per stud) on every `Studded` cell top
in island-local space (omitting `Tiled` and `Sloped` cells).
-}
studTriangles : IslandPalette -> Island -> Grid -> List ( IslandVertex, IslandVertex, IslandVertex )
studTriangles =
    studTrianglesWithPiers []


{-| Like `studTriangles`, keeping shore cells under piers at `pierBearings`
studded.
-}
studTrianglesWithPiers : List Float -> IslandPalette -> Island -> Grid -> List ( IslandVertex, IslandVertex, IslandVertex )
studTrianglesWithPiers pierBearings palette isl grid =
    let
        pierAnchors =
            pierAnchorSet isl grid pierBearings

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

        studRadius =
            6 * Scenery.metersPerLdu

        studHeight =
            4 * Scenery.metersPerLdu

        colBeach =
            tierColor palette Beach

        colShore =
            tierColor palette Shore

        colGrass =
            tierColor palette Grass

        colHill =
            tierColor palette Hill

        colorFor tier =
            case tier of
                Beach ->
                    colBeach

                Shore ->
                    colShore

                Grass ->
                    colGrass

                Hill ->
                    colHill

        s60 =
            sqrt 3 * 0.5

        rHalf =
            studRadius * 0.5

        rSin =
            studRadius * s60

        n0 =
            vec3 1 0 0

        n1 =
            vec3 0.5 0 -s60

        n2 =
            vec3 -0.5 0 -s60

        n3 =
            vec3 -1 0 0

        n4 =
            vec3 -0.5 0 s60

        n5 =
            vec3 0.5 0 s60

        upNormal =
            vec3 0 1 0

        emitStud cx y cz col acc =
            let
                yTop =
                    y + studHeight

                xPos =
                    cx + studRadius

                xRight =
                    cx + rHalf

                xLeft =
                    cx - rHalf

                xNeg =
                    cx - studRadius

                zTop =
                    cz - rSin

                zBot =
                    cz + rSin

                t0 =
                    { position = vec3 xPos yTop cz, normal = upNormal, color = col, studs = 1 }

                t1 =
                    { position = vec3 xRight yTop zTop, normal = upNormal, color = col, studs = 1 }

                t2 =
                    { position = vec3 xLeft yTop zTop, normal = upNormal, color = col, studs = 1 }

                t3 =
                    { position = vec3 xNeg yTop cz, normal = upNormal, color = col, studs = 1 }

                t4 =
                    { position = vec3 xLeft yTop zBot, normal = upNormal, color = col, studs = 1 }

                t5 =
                    { position = vec3 xRight yTop zBot, normal = upNormal, color = col, studs = 1 }

                b0 =
                    { position = vec3 xPos y cz, normal = n0, color = col, studs = 0 }

                b1 =
                    { position = vec3 xRight y zTop, normal = n1, color = col, studs = 0 }

                b2 =
                    { position = vec3 xLeft y zTop, normal = n2, color = col, studs = 0 }

                b3 =
                    { position = vec3 xNeg y cz, normal = n3, color = col, studs = 0 }

                b4 =
                    { position = vec3 xLeft y zBot, normal = n4, color = col, studs = 0 }

                b5 =
                    { position = vec3 xRight y zBot, normal = n5, color = col, studs = 0 }

                s0 =
                    { position = vec3 xPos yTop cz, normal = n0, color = col, studs = 0 }

                s1 =
                    { position = vec3 xRight yTop zTop, normal = n1, color = col, studs = 0 }

                s2 =
                    { position = vec3 xLeft yTop zTop, normal = n2, color = col, studs = 0 }

                s3 =
                    { position = vec3 xNeg yTop cz, normal = n3, color = col, studs = 0 }

                s4 =
                    { position = vec3 xLeft yTop zBot, normal = n4, color = col, studs = 0 }

                s5 =
                    { position = vec3 xRight yTop zBot, normal = n5, color = col, studs = 0 }
            in
            ( t0, t1, t2 )
                :: ( t0, t2, t3 )
                :: ( t0, t3, t4 )
                :: ( t0, t4, t5 )
                :: ( b0, b1, s1 )
                :: ( b0, s1, s0 )
                :: ( b1, b2, s2 )
                :: ( b1, s2, s1 )
                :: ( b2, b3, s3 )
                :: ( b2, s3, s2 )
                :: ( b3, b4, s4 )
                :: ( b3, s4, s3 )
                :: ( b4, b5, s5 )
                :: ( b4, s5, s4 )
                :: ( b5, b0, s0 )
                :: ( b5, s0, s5 )
                :: acc

        stepCell ix iz acc =
            case ( cellAt ix iz grid, surfaceAtCell pierAnchors isl grid ix iz ) of
                ( Just cell, Just Studded ) ->
                    let
                        cx =
                            -half + (toFloat ix + 0.5) * stepX

                        cz =
                            -half + (toFloat iz + 0.5) * stepZ

                        y =
                            heightOfPlates isl cell.plates
                    in
                    emitStud cx y cz (colorFor cell.tier) acc

                _ ->
                    acc
    in
    List.foldl
        (\iz acc -> List.foldl (\ix a -> stepCell ix iz a) acc (List.range 0 (rw - 1)))
        []
        (List.range 0 (rd - 1))
