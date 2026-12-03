module Sails.IslandMesh exposing
    ( CourseMesh
    , FarPieces
    , IslandMeshes
    , IslandVertex
    , NearProps
    , Placed
    , applyBuiltPlot
    , build
    , builtPlotItem
    , ensureNearProps
    , ensureNearShells
    , farMeshes
    , forCourse
    , groundHeight
    , isLandmark
    , pierFor
    , proxyTriangles
    , removePlotMarker
    , restorePlotMarker
    , splitFar
    , triangles
    )

{-| Stepped 4-tier LDraw brick island shells (`Sails.IslandMesh`) shaded with
`Sails.OceanShader.islandFragmentShader`.

Each island (`Hub`, `HarbourIsle`, `TreasureIsle`, `Skerry`) picks one of its
role's baked LDraw brick templates (`Sails.IslandTemplates`), resamples it onto
an even-dimensioned `0.70 m` (`studPitch`) stud grid centred on `(isl.x, isl.z)`
(`Sails.IslandGrid.toBrickGrid`), and builds its WebGL mesh and O(1) ground
height lookup through `Sails.IslandGrid`:

1.  Studded `beach` foundation rising from the seabed (`seabedY`) to
    `Physics.beachHeight`.
2.  Stepped `shore` cliff riser and coastal terrace (`plates = 4`).
3.  Grassy plateau (`grass`) at `Physics.grassHeight` (`plates = 6`).
4.  Central `hill` tier (`plates = 8`) and summit cap (`plates = 10`,
    `-0.6 + 0.94 * height`) matching `Sails.Render.landmarkPos`.

Near islands (`entry.studs`) include real 3D 6-sided cylindrical studs on every
occupied cell top (`Sails.IslandGrid.studTriangles`), while greedy rectangle
merging keeps the baseplate terraces and cliff walls compact. Distant islands
(`entry.far` and `farPieces`) omit 3D studs to keep far rendering lightweight.

The island's dressing is planned here too, once per voyage
(`Sails.IslandDressing.plans` of the course's map, the same on every seat):
`forCourse` keeps each island's items for `Sails.Render` to draw in real
bricks when the island is near the camera, and bakes the far look of all of
them (`Sails.IslandDecor.proxyOf`: a few boxes and roof prisms per tree and
house, in their colours) together with the shell into one `far` mesh, so an
island far off costs a single draw call.

-}

import Dict exposing (Dict)
import Game.BrickLook as BrickLook
import Game.BrickProps as BrickProps
import Math.Matrix4 as Mat4 exposing (Mat4)
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Math.Vector4 exposing (Vec4, vec4)
import Sails.Archipelago as Archipelago
import Sails.IslandDecor as Decor exposing (Shape(..))
import Sails.IslandDressing as Dressing exposing (Item, PlotPlan)
import Sails.IslandGrid as IslandGrid exposing (Grid)
import Sails.IslandTemplates as IslandTemplates
import Sails.Scenery as Scenery
import Sails.Types exposing (Course, Island)
import Sails.World as World exposing (IslandPalette)
import WebGL


{-| Vertex matching `Game.BrickLook.SurfaceVaryings` in island-local space
(metres around the island's centre; translated to `(isl.x, 0, isl.z)` in the
shader so the stud grid stays locked to world XZ coordinates).
-}
type alias IslandVertex =
    { position : Vec3
    , normal : Vec3
    , color : Vec3
    , studs : Float
    }


{-| Pre-built procedural meshes for every island in a course, cached once per
voyage so zero WebGL buffers are rebuilt per frame.
-}
type alias CourseMesh =
    List IslandMeshes


{-| Merged static non-destructible dressing props for a near island:
`static` holds trees, rocks, fences, etc.; `small` holds bushes, flowers,
and lamps drawn only within `smallPropRange`.
-}
type alias NearProps =
    { static : Maybe BrickProps.PropModel
    , small : Maybe BrickProps.PropModel
    }


{-| One island's meshes: the `bareShell` (baseplate terraces and cliffs without
3D studs), the lazily-built `studs` (real 3D 6-sided cylindrical studs for
near islands), the `far` mesh (the bare shell with the far proxies of its
dressing baked in) and the dressing's items, with what `Sails.Render` needs to
draw them worked out once per voyage instead of on every frame: each item's
placement (`placed`), the hub's landmarks among them (`landmarks`) and the prop
models the island needs (`propNames`, each once).

`farPieces` is Nothing until a building of the island falls; from then on the
far look is drawn from it (`farMeshes`) instead of `far`.

-}
type alias IslandMeshes =
    { island : Island
    , bareShell : Maybe (WebGL.Mesh IslandVertex)
    , studs : Maybe (WebGL.Mesh IslandVertex)
    , far : Maybe (WebGL.Mesh IslandVertex)
    , farPieces : Maybe FarPieces
    , nearProps : Maybe NearProps
    , items : List Item
    , plots : List PlotPlan
    , placed : List Placed
    , landmarks : List Placed
    , propNames : List String
    , pierBearings : List Float
    , piers : List ( Float, IslandGrid.PierPlacement )
    }


{-| An item of an island's dressing placed in the world: its model matrix at
the islands' one brick scale, the centre and radius of the sphere it is culled
by, its tint (for its colour-16 parts), and an optional compiled `PropModel`
for player-built plots.
-}
type alias Placed =
    { item : Item
    , model : Mat4
    , centre : Vec3
    , radius : Float
    , tint : Vec4
    , customProp : Maybe BrickProps.PropModel
    }


placeItem : Item -> Placed
placeItem it =
    let
        s =
            it.spot

        c =
            BrickLook.colour it.tint
    in
    { item = it
    , model =
        Mat4.makeTranslate3 s.x s.y s.z
            |> Mat4.rotate (degrees s.bearing) (vec3 0 1 0)
            |> Mat4.scale3 Scenery.metersPerLdu Scenery.metersPerLdu Scenery.metersPerLdu
    , centre = vec3 s.x (s.y + 0.5 * it.height) s.z
    , radius = max it.reach (0.6 * it.height)
    , tint = vec4 (Vec3.getX c) (Vec3.getY c) (Vec3.getZ c) 1
    , customProp = Nothing
    }


{-| The hub's landmarks, seen from across the course, so drawn in real bricks
even on an island far off.
-}
isLandmark : String -> Bool
isLandmark prop =
    prop == "fort" || prop == "dec:lighthouse" || prop == "dec:cairn"


uniqueNames : List String -> List String
uniqueNames names =
    List.foldl
        (\n acc ->
            if List.member n acc then
                acc

            else
                n :: acc
        )
        []
        names


{-| Build the cached island meshes for a whole course (`Course.islands`) using
the map's `World.islandPalette`.
-}
forCourse : Course -> CourseMesh
forCourse course =
    let
        palette =
            World.islandPalette course.map

        plans =
            Dressing.plans (Archipelago.generate course.map)

        planOf isl =
            plans
                |> List.filter (\p -> p.island == isl)
                |> List.head

        dockIslandOf p =
            course.islands
                |> List.sortBy (\i -> sqrt ((p.x - i.x) ^ 2 + (p.z - i.z) ^ 2) - i.radius)
                |> List.head

        pierBearingsOf isl =
            let
                harbourBearings =
                    course.waypoints
                        |> List.filterMap
                            (\wp ->
                                let
                                    p =
                                        Vec3.toRecord wp.position
                                in
                                case dockIslandOf p of
                                    Just dockIsl ->
                                        if dockIsl == isl then
                                            Just (180 / pi * atan2 (p.x - isl.x) (p.z - isl.z))

                                        else
                                            Nothing

                                    Nothing ->
                                        Nothing
                            )

                townBearings =
                    course.towns
                        |> List.filter (\t -> t.island == isl)
                        |> List.map .bearing
            in
            harbourBearings ++ townBearings
    in
    List.map
        (\isl ->
            let
                pierBearings =
                    pierBearingsOf isl

                plan =
                    planOf isl

                items =
                    Maybe.map .items plan |> Maybe.withDefault []

                plots =
                    Maybe.map .plots plan |> Maybe.withDefault []

                placed =
                    List.map placeItem items

                piers =
                    if List.isEmpty pierBearings then
                        []

                    else
                        let
                            grid =
                                gridFor isl
                        in
                        List.map (\b -> ( b, IslandGrid.pierPlacement isl grid b )) pierBearings
            in
            { island = isl
            , bareShell = Nothing
            , studs = Nothing
            , far = Nothing
            , farPieces = Nothing
            , nearProps = Nothing
            , items = items
            , plots = plots
            , placed = placed
            , landmarks = List.filter (\p -> isLandmark p.item.prop) placed
            , propNames = uniqueNames (List.map .prop items)
            , pierBearings = pierBearings
            , piers = piers
            }
        )
        course.islands


{-| Populate `entry.far`, and (for any island whose shore is near `eyePos` or
whose far look was split) `entry.bareShell` and `entry.studs`.
Evicts `entry.bareShell` beyond `145` m (unless `farPieces /= Nothing`) and
`entry.studs` beyond `nearRange + 25` m (hysteresis), and staggers distant
(`shoreDist > 140`) `far` builds to at most 2 islands per frame.
Returns the list unchanged without allocating when no island needs updating.
-}
ensureNearShells : IslandPalette -> Float -> Vec3 -> CourseMesh -> CourseMesh
ensureNearShells palette nearRange eyePos meshes =
    let
        studEvictRange =
            nearRange + 25

        shellNearRange =
            max nearRange 120

        shellEvictRange =
            shellNearRange + 25

        farStaggerRange =
            140

        shoreDist entry =
            Vec3.distance eyePos (vec3 entry.island.x 0 entry.island.z)
                - entry.island.radius

        needsFar entry =
            entry.far == Nothing

        needsBareShell entry =
            entry.bareShell == Nothing && (shoreDist entry < shellNearRange || entry.farPieces /= Nothing)

        evictBareShell entry =
            entry.bareShell /= Nothing && shoreDist entry > shellEvictRange && entry.farPieces == Nothing

        needsStuds entry =
            nearRange > 0 && shoreDist entry < nearRange && entry.studs == Nothing

        evictStuds entry =
            entry.studs /= Nothing && (nearRange <= 0 || shoreDist entry > studEvictRange)

        distantBuildIndices =
            meshes
                |> List.indexedMap (\i entry -> ( i, shoreDist entry, entry ))
                |> List.filter (\( _, d, entry ) -> d > farStaggerRange && needsFar entry)
                |> List.sortBy (\( _, d, _ ) -> d)
                |> List.take 2
                |> List.map (\( i, _, _ ) -> i)

        shouldBuildFar i entry =
            needsFar entry
                && (shoreDist entry <= farStaggerRange || List.member i distantBuildIndices)

        needsWork i entry =
            shouldBuildFar i entry || needsBareShell entry || evictBareShell entry || needsStuds entry || evictStuds entry

        hasPendingWork i remaining =
            case remaining of
                [] ->
                    False

                entry :: rest ->
                    if needsWork i entry then
                        True

                    else
                        hasPendingWork (i + 1) rest
    in
    if hasPendingWork 0 meshes then
        List.indexedMap
            (\i entry ->
                if needsWork i entry then
                    let
                        isl =
                            entry.island

                        brickGrid =
                            gridFor isl

                        buildFar =
                            shouldBuildFar i entry

                        buildBare =
                            needsBareShell entry

                        shellTris =
                            if buildFar || buildBare then
                                IslandGrid.toTrianglesWithPiers entry.pierBearings palette isl brickGrid

                            else
                                []

                        bareShell =
                            if evictBareShell entry then
                                Nothing

                            else if buildBare then
                                Just (WebGL.triangles shellTris)

                            else
                                entry.bareShell

                        far =
                            case entry.far of
                                Just m ->
                                    Just m

                                Nothing ->
                                    if buildFar then
                                        Just (WebGL.triangles (shellTris ++ proxyTriangles isl entry.items))

                                    else
                                        Nothing

                        studs =
                            if evictStuds entry then
                                Nothing

                            else if needsStuds entry then
                                Just (WebGL.triangles (IslandGrid.studTrianglesWithPiers entry.pierBearings palette isl brickGrid))

                            else
                                entry.studs
                    in
                    { entry | bareShell = bareShell, studs = studs, far = far }

                else
                    entry
            )
            meshes

    else
        meshes


{-| Look up a cached `PierPlacement` for `isl` at `rawBearing` in `meshes`,
falling back to computing it if not cached.
-}
pierFor : CourseMesh -> Island -> Float -> IslandGrid.PierPlacement
pierFor meshes isl rawBearing =
    let
        findInPiers ps =
            case ps of
                ( b, p ) :: rest ->
                    if b == rawBearing then
                        Just p

                    else
                        findInPiers rest

                [] ->
                    Nothing

        findInMeshes ms =
            case ms of
                entry :: rest ->
                    if entry.island == isl then
                        findInPiers entry.piers

                    else
                        findInMeshes rest

                [] ->
                    Nothing
    in
    case findInMeshes meshes of
        Just p ->
            p

        Nothing ->
            IslandGrid.pierPlacement isl (gridFor isl) rawBearing


{-| Bake static non-destructible dressing props (`nearProps`) for at most 1
island per frame (prioritized by `shoreDist`) whose shore is within `nearRange`
metres of `eyePos` and whose `propNames` are all loaded in `props`, and evict
`nearProps` once the camera moves beyond `nearRange + 25` metres (hysteresis).
Destructible props (`isDestructible`) are excluded so fallen buildings can
still be dropped individually without re-merging. Returns the list unchanged
without allocating when no island needs updating.
-}
ensureNearProps : (String -> Bool) -> Float -> Vec3 -> Dict String BrickProps.PropModel -> CourseMesh -> CourseMesh
ensureNearProps isDestructible nearRange eyePos props meshes =
    let
        evictRange =
            nearRange + 25

        shoreDist entry =
            Vec3.distance eyePos (vec3 entry.island.x 0 entry.island.z)
                - entry.island.radius

        needsBake entry =
            entry.nearProps
                == Nothing
                && shoreDist entry
                < nearRange
                && List.all (\name -> Dict.member name props) entry.propNames

        needsEvict entry =
            entry.nearProps /= Nothing && shoreDist entry > evictRange

        bakeTargetIndex =
            meshes
                |> List.indexedMap (\i entry -> ( i, shoreDist entry, entry ))
                |> List.filter (\( _, _, entry ) -> needsBake entry)
                |> List.sortBy (\( _, d, _ ) -> d)
                |> List.head
                |> Maybe.map (\( i, _, _ ) -> i)

        shouldBake i entry =
            Just i == bakeTargetIndex

        needsWork i entry =
            shouldBake i entry || needsEvict entry

        hasPendingWork i remaining =
            case remaining of
                [] ->
                    False

                entry :: rest ->
                    if needsWork i entry then
                        True

                    else
                        hasPendingWork (i + 1) rest
    in
    if hasPendingWork 0 meshes then
        List.indexedMap
            (\i entry ->
                if needsEvict entry then
                    { entry | nearProps = Nothing }

                else if shouldBake i entry then
                    let
                        toMerge =
                            List.filterMap
                                (\p ->
                                    if p.customProp /= Nothing || isDestructible p.item.prop then
                                        Nothing

                                    else
                                        Dict.get p.item.prop props
                                            |> Maybe.map (\prop -> { prop = prop, model = p.model, tint = p.tint })
                                )

                        ( smallItems, largeItems ) =
                            List.partition (\p -> p.item.small) entry.placed

                        bake list =
                            case toMerge list of
                                [] ->
                                    Nothing

                                merged ->
                                    Just (BrickProps.merge merged)
                    in
                    { entry
                        | nearProps =
                            Just
                                { static = bake largeItems
                                , small = bake smallItems
                                }
                    }

                else
                    entry
            )
            meshes

    else
        meshes


{-| The dressing `Item` representing a player-built building on a `PlotPlan`.
-}
builtPlotItem : PlotPlan -> Item
builtPlotItem plot =
    { prop = "built:" ++ plot.id
    , spot = plot.spot
    , tint = 16
    , small = False
    , reach = 0.5 * toFloat (max plot.widthStuds plot.depthStuds) * IslandGrid.studPitch
    , height = 3.5
    }


findPlot : String -> IslandMeshes -> Maybe PlotPlan
findPlot plotId entry =
    List.filter (\p -> p.id == plotId) entry.plots
        |> List.head


isPlotMarkerFor : PlotPlan -> Item -> Bool
isPlotMarkerFor plot it =
    it.prop == "dec:plot" && it.spot == plot.spot


isBuiltFor : String -> Item -> Bool
isBuiltFor plotId it =
    it.prop == "built:" ++ plotId


{-| Remove the `"dec:plot"` marker for `plotId` from `items`, `placed`, and
`farPieces` (if split), and invalidate `nearProps` so static props re-bake
without the marker.
-}
removePlotMarker : String -> IslandMeshes -> IslandMeshes
removePlotMarker plotId entry =
    case findPlot plotId entry of
        Just plot ->
            let
                keep it =
                    not (isPlotMarkerFor plot it)
            in
            { entry
                | items = List.filter keep entry.items
                , placed = List.filter (\p -> keep p.item) entry.placed
                , farPieces = Maybe.map (\fp -> { fp | pieces = List.filter (\( it, _ ) -> keep it) fp.pieces }) entry.farPieces
                , nearProps = Nothing
            }

        Nothing ->
            entry


{-| Restore the `"dec:plot"` marker for `plotId` (removing any built building
on that plot) so the empty plot pad is shown again.
-}
restorePlotMarker : String -> IslandMeshes -> IslandMeshes
restorePlotMarker plotId entry =
    case findPlot plotId entry of
        Just plot ->
            let
                keep it =
                    not (isBuiltFor plotId it) && not (isPlotMarkerFor plot it)

                marker =
                    Dressing.plotItem plot

                propNames =
                    if List.member "dec:plot" entry.propNames then
                        entry.propNames

                    else
                        "dec:plot" :: entry.propNames
            in
            { entry
                | items = List.filter keep entry.items ++ [ marker ]
                , placed = List.filter (\p -> keep p.item) entry.placed ++ [ placeItem marker ]
                , farPieces = Maybe.map (\fp -> { fp | pieces = List.filter (\( it, _ ) -> keep it) fp.pieces }) entry.farPieces
                , propNames = propNames
                , nearProps = Nothing
            }

        Nothing ->
            entry


{-| Replace the `"dec:plot"` marker for `plotId` with the compiled `PropModel`
in `items`, `placed`, and `farPieces` (if split).
-}
applyBuiltPlot : String -> BrickProps.PropModel -> IslandMeshes -> IslandMeshes
applyBuiltPlot plotId propModel entry =
    case findPlot plotId entry of
        Just plot ->
            let
                keep it =
                    not (isPlotMarkerFor plot it) && not (isBuiltFor plotId it)

                builtIt =
                    builtPlotItem plot

                basePlaced =
                    placeItem builtIt

                builtPlaced =
                    { basePlaced | customProp = Just propModel }

                farPieces =
                    Maybe.map
                        (\fp ->
                            let
                                proxyMesh =
                                    WebGL.triangles (proxyTriangles entry.island [ { builtIt | prop = "dec:house:cottage" } ])
                            in
                            { fp | pieces = List.filter (\( it, _ ) -> keep it) fp.pieces ++ [ ( builtIt, proxyMesh ) ] }
                        )
                        entry.farPieces
            in
            { entry
                | items = List.filter keep entry.items ++ [ builtIt ]
                , placed = List.filter (\p -> keep p.item) entry.placed ++ [ builtPlaced ]
                , farPieces = farPieces
                , nearProps = Nothing
            }

        Nothing ->
            entry


{-| An island's far look split, once, so that buildings can fall out of it
without the island being baked again: the `base` (the shell and the far
proxies of every item that cannot fall) and one small mesh per standing
building (`pieces`, by its dressing item). A fallen building's piece is only
dropped from the list; no mesh is built.
-}
type alias FarPieces =
    { base : WebGL.Mesh IslandVertex
    , pieces : List ( Item, WebGL.Mesh IslandVertex )
    }


{-| Split an island's far look (`FarPieces`) by `canFall` over its current
items: the proxies of the items that cannot fall in `base` (drawn alongside
`entry.bareShell` by `farMeshes`) and one piece per item that can (small items
have no proxy, so no piece). Baked once per island per voyage, at its first
fall.
-}
splitFar : IslandPalette -> (Item -> Bool) -> IslandMeshes -> FarPieces
splitFar _ canFall entry =
    let
        isl =
            entry.island

        ( falling, fixed ) =
            List.partition canFall entry.items
    in
    { base = WebGL.triangles (proxyTriangles isl fixed)
    , pieces =
        falling
            |> List.filter (\it -> not it.small)
            |> List.map (\it -> ( it, WebGL.triangles (proxyTriangles isl [ it ]) ))
    }


{-| The meshes of an island's far look: its baked `far` mesh, or once a
building has fallen `entry.bareShell`, the fixed `base` proxies and the
standing buildings' `pieces`.
-}
farMeshes : IslandMeshes -> List (WebGL.Mesh IslandVertex)
farMeshes entry =
    case entry.farPieces of
        Nothing ->
            case entry.far of
                Just mesh ->
                    [ mesh ]

                Nothing ->
                    []

        Just fp ->
            case entry.bareShell of
                Just shell ->
                    shell :: fp.base :: List.map Tuple.second fp.pieces

                Nothing ->
                    fp.base :: List.map Tuple.second fp.pieces


{-| The far proxies of an island's items (small props have none), in the
island-local space of `triangles`, facing outwards.
-}
proxyTriangles : Island -> List Item -> List ( IslandVertex, IslandVertex, IslandVertex )
proxyTriangles isl items =
    items
        |> List.filter (\it -> not it.small)
        |> List.concatMap
            (\it ->
                let
                    m =
                        Mat4.makeTranslate3 (it.spot.x - isl.x) it.spot.y (it.spot.z - isl.z)
                            |> Mat4.rotate (degrees it.spot.bearing) (vec3 0 1 0)

                    paint c =
                        if c == 16 then
                            BrickLook.colour it.tint

                        else
                            BrickLook.colour c

                    place ( a, b, c ) colour =
                        flatTri (Mat4.transform m a) (Mat4.transform m b) (Mat4.transform m c) colour 0
                in
                List.concatMap
                    (\shape ->
                        let
                            ( tris, colour ) =
                                shapeTriangles shape
                        in
                        List.map (\t -> place t (paint colour)) tris
                    )
                    (Decor.proxyOf it.prop)
            )


{-| A proxy shape's triangles, wound counter-clockwise seen from outside, and
its LDraw colour. Boxes have no bottom.
-}
shapeTriangles : Shape -> ( List ( Vec3, Vec3, Vec3 ), Int )
shapeTriangles shape =
    case shape of
        Box b ->
            let
                c =
                    vec3 b.x b.y b.z

                face n hn u hu v hv =
                    let
                        o =
                            Vec3.add c (Vec3.scale hn n)

                        at su sv =
                            Vec3.add o (Vec3.add (Vec3.scale (su * hu) u) (Vec3.scale (sv * hv) v))
                    in
                    [ ( at -1 -1, at 1 -1, at 1 1 ), ( at -1 -1, at 1 1, at -1 1 ) ]

                ex =
                    vec3 1 0 0

                ey =
                    vec3 0 1 0

                ez =
                    vec3 0 0 1
            in
            ( face ex b.hx ey b.hy ez b.hz
                ++ face (Vec3.negate ex) b.hx ez b.hz ey b.hy
                ++ face ey b.hy ez b.hz ex b.hx
                ++ face ez b.hz ex b.hx ey b.hy
                ++ face (Vec3.negate ez) b.hz ey b.hy ex b.hx
            , b.colour
            )

        Roof r ->
            let
                p x y z =
                    vec3 (r.x + x) (r.y + y) (r.z + z)

                fl =
                    p -r.hx 0 -r.hz

                fr =
                    p r.hx 0 -r.hz

                bl =
                    p -r.hx 0 r.hz

                br =
                    p r.hx 0 r.hz

                tl =
                    p -r.hx r.h 0

                tr =
                    p r.hx r.h 0
            in
            ( [ ( fl, tl, tr )
              , ( fl, tr, fr ) -- slope towards -Z
              , ( br, tr, tl )
              , ( br, tl, bl ) -- slope towards +Z
              , ( fl, bl, tl ) -- gable end at -X
              , ( fr, tr, br ) -- gable end at +X
              ]
            , r.colour
            )


{-| Compile one island's procedural stepped shell into a `WebGL.Mesh`.
-}
build : IslandPalette -> Island -> WebGL.Mesh IslandVertex
build palette isl =
    WebGL.triangles (triangles palette isl)


{-| Deterministic brick template, 90° rotation, and `0.70 m` stud-grid
resampling chosen for `isl` from its world coordinates.
-}
gridFor : Island -> Grid
gridFor isl =
    IslandTemplates.gridFor isl
        |> IslandGrid.toBrickGrid isl


{-| Generate the brick-grid stepped 4-tier triangles for `isl` in island-local
space (`(0, y, 0)` at center), with consistent counter-clockwise outward
winding suitable for back-face culling and unit normals matching each facet.
-}
triangles : IslandPalette -> Island -> List ( IslandVertex, IslandVertex, IslandVertex )
triangles palette isl =
    IslandGrid.toTriangles palette isl (gridFor isl)


{-| Height (m, world Y) of an island's brick shell at world `(worldX, worldZ)`:
the top of the brick stack under `(worldX, worldZ)`, or `seabedY` outside the
shoreline.
-}
groundHeight : Island -> Float -> Float -> Float
groundHeight isl worldX worldZ =
    IslandGrid.brickHeightAt isl (IslandTemplates.gridFor isl) worldX worldZ


flatTri : Vec3 -> Vec3 -> Vec3 -> Vec3 -> Float -> ( IslandVertex, IslandVertex, IslandVertex )
flatTri p0 p1 p2 color studs =
    let
        raw =
            Vec3.cross (Vec3.sub p1 p0) (Vec3.sub p2 p0)

        normal =
            if Vec3.lengthSquared raw > 1.0e-12 then
                Vec3.normalize raw

            else
                vec3 0 1 0
    in
    ( { position = p0, normal = normal, color = color, studs = studs }
    , { position = p1, normal = normal, color = color, studs = studs }
    , { position = p2, normal = normal, color = color, studs = studs }
    )
