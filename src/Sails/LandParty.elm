module Sails.LandParty exposing
    ( Band
    , Ground
    , Input
    , LandTreasure
    , LandingFacts
    , Obstacle
    , Party(..)
    , PirateLanding
    , Shore
    , Stage(..)
    , aboard
    , bandDue
    , bandPace
    , bandSize
    , bandSpacing
    , bandSpeed
    , canLand
    , captureReach
    , captured
    , collectLandTreasure
    , groundOf
    , landBand
    , landTreasureClearance
    , landTreasureReach
    , landTreasures
    , landXFootprint
    , landXScale
    , landXTiles
    , landingIsland
    , landingPosition
    , landingReach
    , landingSeconds
    , landingShare
    , landingSite
    , nearbyPlot
    , newBand
    , pirateDelay
    , pirateLanding
    , pirateStep
    , returned
    , shoreEdge
    , startReturn
    , step
    , turnRate
    , walkShare
    , walkSpeed
    )

{-| The land party: three microfigures who row ashore from the anchored
ship to explore an island on foot, and row back.

The party is either `Aboard` the ship or `Ashore` on one island (`Shore`),
where it goes through three stages: `Landing` (walking up from the ship's
side at the `shoreEdge` to the `landingSite` in `landingSeconds`),
`OnFoot` (walking about the island) and `Returning` (walking back to the
ship's side at `walkSpeed`, then on board: `returned`).

A party may land (`canLand`) only while racing, anchored and not wrecked,
next to an island that is not a `Skerry` (bare rock), with the boat within
`landingReach` of the island's shore. The island it lands on is the
nearest one that is not a skerry (`landingIsland`), so a rock nearer the
boat does not hide the island beside it. It lands on the beach terrace on the
island's side facing the boat, at the same share of the radius as a
treasure chest (`landingShare`).

On foot (`step`) the party walks forward or back along its heading at
`walkSpeed` and turns at `turnRate`, within `walkShare` of the island's
radius from its centre, stepping round the island's larger dressing items
(`groundOf`), on the island's ground (`IslandMesh.groundHeight`). It may
walk once its `landingSeconds` walk up to the landing site is over.

Each island that is not a `Skerry` hides one land treasure, a red X on
its grass (`landTreasures`), that only the party on foot can dig up
(`collectLandTreasure`): it pays `Sails.Coins.treasureChest`, as a chest at
sea, once per run (`CourseProgress.landFound`), and is a bonus, not part of
`Sails.Coins.courseTargetWith`.

While the party is `OnFoot`, a band of pirates may come after it
(`Band`): once it has been on foot for `pirateDelay` seconds, the nearest
hostile ship still afloat (`pirateLanding`: of any faction but the
player's) lands `bandSize` pirates on the shore point facing that ship
(`landBand`), who walk straight at the party at `bandPace` times its
`walkSpeed` (`pirateStep`, `bandSpeed`) on the island's ground, within the
same `walkShare` of its radius. A pirate within `captureReach` of the party
catches it (`captured`); the party cannot fight, but it can outrun them.
At most one band lands per visit (`landed`), and none once every hostile
ship of the sea is sunk. A sea without hostile ships (`Sails.Difficulty`
NoNpcs) never lands the band: nothing comes ashore from the island, so the
sea stays peaceful.

The land party is local only. In an online room crewmates see the ship
lying at anchor, but not each other's parties: the room's telemetry
(`Pages.Sail.multiplayerTelemetry`) has a fixed shape, one ship per
player, and the land treasure and the pirates sunk are already counted per
player, so a landing has nothing the crew needs to share.

This module is pure: no rendering, no view.

-}

import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Random
import Sails.Coins as Coins
import Sails.IslandDressing as Dressing
import Sails.IslandGrid as IslandGrid
import Sails.IslandMesh as IslandMesh
import Sails.IslandTemplates as IslandTemplates
import Sails.Physics as Physics
import Sails.Scenery as Scenery
import Sails.Types exposing (CourseProgress, Faction(..), Island, IslandRole(..))


{-| Where the land party is: on board the ship, or ashore on an island.
-}
type Party
    = Aboard
    | Ashore Shore


{-| What the party ashore is doing: stepping out of the boat, walking about
the island, or heading back to the boat.
-}
type Stage
    = Landing
    | OnFoot
    | Returning


{-| The party ashore: the island's index in `Course.islands`, its stage,
where it is (world metres, Y the ground under it), the compass heading it
walks in (degrees, as the boat's), its walking speed (m/s), the spot it
landed at, the seconds since it landed, the ship's side it stepped off at
(`landFrom`, the start of the landing walk) and the ship's side it walks
back to (`returnTo`, set by `startReturn`).
-}
type alias Shore =
    { island : Int
    , stage : Stage
    , position : Vec3
    , heading : Float
    , speed : Float
    , landingSpot : Vec3
    , sinceLanded : Float
    , landFrom : Vec3
    , returnTo : Vec3
    }


{-| What `canLand` needs to know: whether a race is on, the ship is anchored
or wrecked, where the boat is, and the island nearest it (if any).
-}
type alias LandingFacts =
    { racing : Bool
    , anchored : Bool
    , wrecked : Bool
    , boat : Vec3
    , island : Maybe Island
    }


{-| The party at the start of a voyage: on board.
-}
aboard : Party
aboard =
    Aboard


{-| How far (m) beyond the rock the boat bumps off (the island's radius plus
`Physics.boatRadius`) the boat may lie for the party to land: 12 m, so the
whole mooring circle of a harbour (`Sails.Archipelago.dockPoint`, 3 m off
the shore, 10 m round, up to 13 m off the shore) is within reach, and a
boat anchored anywhere next to an island may land.
-}
landingReach : Float
landingReach =
    12.0


{-| Share of the island's radius out from its centre where the party lands:
on the beach terrace just inside the shore, where treasure chests stand.
-}
landingShare : Float
landingShare =
    0.86


{-| Whether the land party may go ashore now: racing, anchored, not wrecked,
and the nearest island is not a `Skerry` and its shore within `landingReach`
of the boat's bumping circle.
-}
canLand : LandingFacts -> Bool
canLand facts =
    case facts.island of
        Just isl ->
            facts.racing
                && facts.anchored
                && not facts.wrecked
                && (isl.role /= Skerry)
                && (distanceTo isl facts.boat <= isl.radius + Physics.boatRadius + landingReach)

        Nothing ->
            False


{-| The spot where the party lands on an island from a boat: on the
island's bearing towards the boat, `landingShare` of its radius out, at the
beach's height (`Physics.beachHeight`), as a treasure chest stands.
-}
landingSite : Island -> Vec3 -> Vec3
landingSite isl boat =
    let
        p =
            Vec3.toRecord boat

        bearing =
            atan2 (p.x - isl.x) (p.z - isl.z) * 180 / pi

        spot =
            Physics.shorePoint isl bearing landingShare
    in
    vec3 (Vec3.getX spot) (Physics.beachHeight isl) (Vec3.getZ spot)


{-| The ship's side on an island's shore: the point of the island's shore
edge (its `radius` out from its centre) nearest a point (the boat), on the
island's ground there (`IslandMesh.groundHeight`).
-}
shoreEdge : Island -> Vec3 -> Vec3
shoreEdge isl point =
    let
        p =
            Vec3.toRecord point

        dx =
            p.x - isl.x

        dz =
            p.z - isl.z

        d =
            sqrt (dx * dx + dz * dz)

        ( ux, uz ) =
            if d < 1.0e-9 then
                ( 1, 0 )

            else
                ( dx / d, dz / d )

        ( shoreX, shoreZ ) =
            ( isl.x + ux * isl.radius, isl.z + uz * isl.radius )
    in
    vec3 shoreX (IslandMesh.groundHeight isl shoreX shoreZ) shoreZ


{-| Where the landing party is `sinceLanded` seconds into its landing
walk: on the straight line from `landFrom` to `landingSpot`, the share
`sinceLanded / landingSeconds` (clamped to 0 .. 1) of the way along, at a
steady pace, on the island's ground (`IslandMesh.groundHeight`) there.
-}
landingPosition : Island -> Shore -> Vec3
landingPosition isl shore =
    let
        t =
            clamp 0 1 (shore.sinceLanded / landingSeconds)

        a =
            Vec3.toRecord shore.landFrom

        b =
            Vec3.toRecord shore.landingSpot

        ( x, z ) =
            if t >= 1 then
                ( b.x, b.z )

            else
                ( a.x + (b.x - a.x) * t, a.z + (b.z - a.z) * t )
    in
    vec3 x (IslandMesh.groundHeight isl x z) z


{-| The party on foot heading back to the ship: `Returning`, to the ship's
side nearest the boat (`shoreEdge`). Only a party `OnFoot` sets off; one
still landing or already returning is left as it is.
-}
startReturn : Island -> Vec3 -> Shore -> Shore
startReturn isl boat shore =
    case shore.stage of
        OnFoot ->
            { shore | stage = Returning, returnTo = shoreEdge isl boat, speed = 0 }

        _ ->
            shore


{-| Whether the returning party has reached the ship's side (and so boards).
-}
returned : Shore -> Bool
returned shore =
    shore.stage == Returning && flatDistance shore.position shore.returnTo <= 1.0e-6


{-| How near (m, flat) the party on foot must be to a buildable plot to open
the plot builder.
-}
plotReach : Float
plotReach =
    2.8


{-| The nearest buildable plot within `plotReach` of the party while it is
`OnFoot`, or `Nothing` while landing, returning, or farther away.
-}
nearbyPlot : List Dressing.PlotPlan -> Shore -> Maybe Dressing.PlotPlan
nearbyPlot plots shore =
    if shore.stage /= OnFoot then
        Nothing

    else
        plots
            |> List.filter (\p -> p.island == shore.island)
            |> List.filterMap
                (\p ->
                    let
                        dist =
                            flatDistance shore.position (vec3 p.spot.x p.spot.y p.spot.z)
                    in
                    if dist <= plotReach then
                        Just ( dist, p )

                    else
                        Nothing
                )
            |> List.sortBy Tuple.first
            |> List.head
            |> Maybe.map Tuple.second


flatDistance : Vec3 -> Vec3 -> Float
flatDistance a b =
    sqrt ((Vec3.getX a - Vec3.getX b) ^ 2 + (Vec3.getZ a - Vec3.getZ b) ^ 2)


{-| The island the party would land on from a point (the boat): the one
that is not a `Skerry` whose shore is nearest, with its index in the list.
A skerry has nowhere to land, so a skerry nearer the boat is passed over.
-}
landingIsland : List Island -> Vec3 -> Maybe ( Int, Island )
landingIsland islands point =
    islands
        |> List.indexedMap Tuple.pair
        |> List.filter (\( _, isl ) -> isl.role /= Skerry)
        |> List.sortBy (\( _, isl ) -> distanceTo isl point - isl.radius)
        |> List.head


distanceTo : Island -> Vec3 -> Float
distanceTo isl point =
    let
        p =
            Vec3.toRecord point

        dx =
            p.x - isl.x

        dz =
            p.z - isl.z
    in
    sqrt (dx * dx + dz * dz)


{-| What the player asks of the party on foot this frame: walk forward,
walk back (both held cancel out) and turn, -1 (left) .. 1 (right), as the
boat's steering.
-}
type alias Input =
    { forward : Bool
    , back : Bool
    , turn : Float
    }


{-| A disc on the ground the party walks round (world metres).
-}
type alias Obstacle =
    { x : Float
    , z : Float
    , r : Float
    }


{-| The island the party walks on and the discs it steps round.
-}
type alias Ground =
    { island : Island
    , obstacles : List Obstacle
    }


{-| Walking speed (m/s) forward and back.
-}
walkSpeed : Float
walkSpeed =
    2.5


{-| How fast (degrees a second) the party turns at full turn.
-}
turnRate : Float
turnRate =
    90


{-| Seconds the party takes to walk from the ship's side up to the landing
site (`Landing`, `landingPosition`) before it may walk (`OnFoot`).
-}
landingSeconds : Float
landingSeconds =
    1.5


{-| The share of the island's radius the party may walk out to from its
centre: on the beach terrace, short of its outer edge.
-}
walkShare : Float
walkShare =
    0.95


{-| The island of an island's meshes as ground to walk on: its larger
dressing items (not the small props, not flat path tiles) stand in the way,
each as a disc of half its bounding reach round its spot.
-}
groundOf : IslandMesh.IslandMeshes -> Ground
groundOf meshes =
    { island = meshes.island
    , obstacles =
        meshes.items
            |> List.filter (\it -> not it.small && it.height >= 0.5)
            |> List.map (\it -> { x = it.spot.x, z = it.spot.z, r = 0.5 * it.reach })
    }


{-| The party ashore after `dt` seconds of the player's `Input`. Landing,
it walks up to the landing site (`landingPosition`, input ignored) and after
`landingSeconds` is `OnFoot` there. On foot it turns (turn
right lowers the heading, as the boat's), walks along its heading (0 along
+X, 90 along -Z), is pushed out of the ground's obstacles, kept within
`walkShare` of the island's radius and set on the ground's height there.
Returning, it walks straight to `returnTo` at `walkSpeed` (input ignored),
facing it, on the ground's height, and stops there (`returned`).
-}
step : Float -> Input -> Ground -> Shore -> Shore
step dt input ground shore =
    let
        since =
            shore.sinceLanded + dt
    in
    case shore.stage of
        Landing ->
            let
                walked =
                    { shore | sinceLanded = since }
            in
            { walked
                | position = landingPosition ground.island walked
                , speed = 0
                , stage =
                    if since >= landingSeconds then
                        OnFoot

                    else
                        Landing
            }

        OnFoot ->
            let
                isl =
                    ground.island

                heading =
                    shore.heading - clamp -1 1 input.turn * turnRate * dt

                speed =
                    (if input.forward then
                        walkSpeed

                     else
                        0
                    )
                        - (if input.back then
                            walkSpeed

                           else
                            0
                          )

                rad =
                    degrees heading

                p =
                    Vec3.toRecord shore.position

                moved =
                    { x = p.x + speed * dt * cos rad, z = p.z - speed * dt * sin rad }

                pushed =
                    List.foldl pushOut moved ground.obstacles

                ( cx, cz ) =
                    clampToIsland isl pushed
            in
            { shore
                | sinceLanded = since
                , heading = heading
                , speed = speed
                , position = vec3 cx (IslandMesh.groundHeight isl cx cz) cz
            }

        Returning ->
            let
                isl =
                    ground.island

                p =
                    Vec3.toRecord shore.position

                q =
                    Vec3.toRecord shore.returnTo

                left =
                    sqrt ((q.x - p.x) ^ 2 + (q.z - p.z) ^ 2)

                stride =
                    walkSpeed * dt

                ( x, z ) =
                    if left <= stride then
                        ( q.x, q.z )

                    else
                        ( p.x + (q.x - p.x) / left * stride, p.z + (q.z - p.z) / left * stride )

                heading =
                    if left < 1.0e-9 then
                        shore.heading

                    else
                        -- 0 along +X, 90 along -Z.
                        atan2 (p.z - q.z) (q.x - p.x) * 180 / pi
            in
            { shore
                | sinceLanded = since
                , heading = heading
                , speed =
                    if left < 1.0e-9 then
                        0

                    else
                        walkSpeed
                , position = vec3 x (IslandMesh.groundHeight isl x z) z
            }


pushOut : Obstacle -> { x : Float, z : Float } -> { x : Float, z : Float }
pushOut o p =
    let
        dx =
            p.x - o.x

        dz =
            p.z - o.z

        d =
            sqrt (dx * dx + dz * dz)
    in
    if d >= o.r || o.r <= 0 then
        p

    else if d < 1.0e-6 then
        { x = o.x + o.r, z = o.z }

    else
        { x = o.x + dx / d * o.r, z = o.z + dz / d * o.r }


clampToIsland : Island -> { x : Float, z : Float } -> ( Float, Float )
clampToIsland isl p =
    let
        dx =
            p.x - isl.x

        dz =
            p.z - isl.z

        d =
            sqrt (dx * dx + dz * dz)

        limit =
            walkShare * isl.radius
    in
    if d <= limit || d < 1.0e-9 then
        ( p.x, p.z )

    else
        ( isl.x + dx / d * limit, isl.z + dz / d * limit )



-- LAND TREASURE


{-| A treasure buried on an island, marked with a red X on its grass: its
`id` (the island's index in `Course.islands`, one X per island), the
island's index and where the X lies (world metres, Y the grass height).
-}
type alias LandTreasure =
    { id : Int
    , island : Int
    , position : Vec3
    }


{-| How near (m, flat) the party on foot must walk to an X to dig it up.
-}
landTreasureReach : Float
landTreasureReach =
    1.5


{-| The tiles of a land treasure's X on the stud lattice (stud steps from
its centre, LDraw x and z): the centre, then one out along each diagonal
(a 3-wide X, `2.1 m` across at `1:1` brick scale).
`Sails.Render.landX` draws them as 1 x 1 tiles.
-}
landXTiles : List ( Int, Int )
landXTiles =
    [ ( 0, 0 ), ( 1, 1 ), ( -1, 1 ), ( 1, -1 ), ( -1, -1 ) ]


{-| The scale of a land treasure's X (metres per LDraw unit): the islands'
exact `1:1` brick scale (`Scenery.metersPerLdu`), so its 1 x 1 tiles align
with the `0.70 m` island studs.
-}
landXScale : Float
landXScale =
    Scenery.metersPerLdu


{-| The corners of every tile of the drawn X, flat (x, z metres from its
centre): each 1 x 1 tile is 20 LDU square round its stud.
-}
landXFootprint : List ( Float, Float )
landXFootprint =
    landXTiles
        |> List.concatMap
            (\( i, j ) ->
                List.map
                    (\( di, dj ) -> ( landXScale * toFloat (20 * i + di), landXScale * toFloat (20 * j + dj) ))
                    [ ( -10, -10 ), ( -10, 10 ), ( 10, -10 ), ( 10, 10 ) ]
            )


{-| The true corner reach of the drawn X (m, flat, from its centre): the
outer corner of a diagonal end tile, 30 LDU out on both axes, so
`sqrt 2 * 30 * landXScale` (about 1.48 m). An X keeps this clear of every
dressing item's disc (half its bounding reach, as `groundOf`) and, where the
grass band is wide enough, of both of the band's edges.
-}
landTreasureClearance : Float
landTreasureClearance =
    sqrt 2 * 30 * landXScale


{-| Seeded spots tried, in turn, for each island's X.
-}
landTreasureTries : Int
landTreasureTries =
    64


{-| The land treasure of a course, one X per island that is not a `Skerry`,
in `Course.islands` order (the course's island meshes, `IslandMesh.forCourse`).

Each X lies on the island's grass band (`Sails.IslandDressing.grassBand`:
inland of the beach terrace, outside the hill) with its whole drawn
footprint (`landXFootprint`) on the flat grass. On a band wide enough, its
centre is kept `landTreasureClearance` in from both edges, at any bearing;
on a narrow band (a small treasure isle) its centre lies on the band's
midpoint and its bearing from the island's centre is squared to the stud
lattice (a multiple of 90 degrees), so only the X's flat sides, not its
diagonal arms, face the band's edges. Of `landTreasureTries` spots seeded
from the island's `x` and `z`, the first whose footprint fits the band and
keeps `landTreasureClearance` clear of every dressing item's disc wins;
if none does, the best of them (fitting first, then farthest from the
dressing). So every seat and every run of a map get the same X.

-}
landTreasures : IslandMesh.CourseMesh -> List LandTreasure
landTreasures meshes =
    meshes
        |> List.indexedMap Tuple.pair
        |> List.filterMap
            (\( i, m ) ->
                if m.island.role == Skerry then
                    Nothing

                else
                    let
                        ( x, z ) =
                            landTreasureSpot m
                    in
                    Just { id = i, island = i, position = vec3 x (Physics.grassHeight m.island) z }
            )


landTreasureSpot : IslandMesh.IslandMeshes -> ( Float, Float )
landTreasureSpot m =
    let
        isl =
            m.island

        grid =
            IslandTemplates.gridFor isl
                |> IslandGrid.toBrickGrid isl

        ( rIn, rOut ) =
            Dressing.grassBand isl

        narrow =
            rOut - rIn < 2 * landTreasureClearance

        ( lo, hi ) =
            if narrow then
                let
                    mid =
                        0.5 * (rIn + rOut)

                    pad =
                        min 0.7 (0.25 * (rOut - rIn))
                in
                ( mid - pad, mid + pad )

            else
                ( rIn + landTreasureClearance, rOut - landTreasureClearance )

        seed =
            Random.initialSeed (round (isl.x * 64) * 7919 + round (isl.z * 64) * 104729)

        spotGen snapCardinal =
            Random.map2
                (\a u ->
                    let
                        r =
                            sqrt (lo * lo + u * (hi * hi - lo * lo))

                        bearing =
                            if narrow && snapCardinal then
                                90 * toFloat (round (a / 90))

                            else
                                a
                    in
                    case IslandGrid.snapToWorldStud { evenX = False, evenZ = False } isl grid ( isl.x + r * sin (degrees bearing), isl.z + r * cos (degrees bearing) ) of
                        Just stud ->
                            ( stud.x, stud.z )

                        Nothing ->
                            ( isl.x + r * sin (degrees bearing), isl.z + r * cos (degrees bearing) )
                )
                (Random.float 0 360)
                (Random.float 0 1)

        -- The first spot apart, so the pick below never needs a default.
        ( ( first, rest ), _ ) =
            Random.step
                (Random.map3
                    (\head cardinalTail freeTail -> ( head, cardinalTail ++ freeTail ))
                    (spotGen True)
                    (Random.list (landTreasureTries // 2 - 1) (spotGen True))
                    (Random.list (landTreasureTries - landTreasureTries // 2) (spotGen False))
                )
                seed

        xHalfSize =
            ( 30 * Scenery.metersPerLdu, 30 * Scenery.metersPerLdu )

        fits ( x, z ) =
            IslandGrid.isFlatFootprint isl grid xHalfSize 0 ( x, z )
                && abs (IslandGrid.heightAt isl grid x z - Physics.grassHeight isl)
                < 1.0e-6
                && List.all
                    (\( dx, dz ) ->
                        let
                            r =
                                sqrt ((x + dx - isl.x) ^ 2 + (z + dz - isl.z) ^ 2)
                        in
                        r >= rIn && r <= rOut
                    )
                    landXFootprint

        discs =
            List.map (\it -> { x = it.spot.x, z = it.spot.z, r = 0.5 * it.reach }) m.items

        clearance ( x, z ) =
            discs
                |> List.map (\d -> sqrt ((x - d.x) ^ 2 + (z - d.z) ^ 2) - d.r)
                |> List.minimum
                |> Maybe.withDefault 1.0e9

        good p =
            fits p && clearance p >= landTreasureClearance

        -- Fitting the band ranks above any clearance from the dressing.
        score p =
            if fits p then
                clearance p

            else
                clearance p - 1.0e12

        narrowExtras =
            if narrow then
                let
                    rw =
                        IslandGrid.rotatedWidth grid

                    rd =
                        IslandGrid.rotatedDepth grid

                    span =
                        grid.worldSpan * isl.radius

                    half =
                        0.5 * span

                    stepX =
                        span / toFloat rw

                    stepZ =
                        span / toFloat rd
                in
                List.concatMap
                    (\iz ->
                        List.filterMap
                            (\ix ->
                                case IslandGrid.cellAt ix iz grid of
                                    Just cell ->
                                        if cell.tier == IslandGrid.Grass then
                                            Just
                                                ( isl.x - half + (toFloat ix + 0.5) * stepX
                                                , isl.z - half + (toFloat iz + 0.5) * stepZ
                                                )

                                        else
                                            Nothing

                                    Nothing ->
                                        Nothing
                            )
                            (List.range 0 (rw - 1))
                    )
                    (List.range 0 (rd - 1))

            else
                []

        candidates =
            (first :: rest) ++ narrowExtras

        best =
            List.foldl
                (\p acc ->
                    if score p > score acc then
                        p

                    else
                        acc
                )
                first
                (rest ++ narrowExtras)
    in
    candidates
        |> List.filter good
        |> List.head
        |> Maybe.withDefault best


{-| The land treasure the party digs up now: on foot (not landing, not
returning, never aboard: the ship's position is never tested), on the X's
island, within `landTreasureReach` of an X not already in `found`.
-}
reachedLandTreasure : Party -> List LandTreasure -> List Int -> List LandTreasure
reachedLandTreasure party treasures found =
    case party of
        Ashore shore ->
            if shore.stage == OnFoot then
                List.filter
                    (\t ->
                        t.island
                            == shore.island
                            && not (List.member t.id found)
                            && flatDistance shore.position t.position
                            <= landTreasureReach
                    )
                    treasures

            else
                []

        Aboard ->
            []


{-| The progress after the party's dig this frame (`reachedLandTreasure`):
each X dug up is added to `landFound` and pays `Coins.treasureChest`; with
the X marks dug up (for the coin pop, sound and toast).
-}
collectLandTreasure : Party -> List LandTreasure -> CourseProgress -> ( CourseProgress, List LandTreasure )
collectLandTreasure party treasures progress =
    case reachedLandTreasure party treasures progress.landFound of
        [] ->
            ( progress, [] )

        dug ->
            ( { progress
                | landFound = progress.landFound ++ List.map .id dug
                , coins = progress.coins + Coins.treasureChest * List.length dug
              }
            , dug
            )



-- PIRATE BAND


{-| The pirates after the party ashore, one per visit: where each pirate
of the band is (world metres, Y the ground under it; none until it has
`landed`), the compass heading the band walks in (degrees, as the
party's), its walking speed (m/s), the seconds the party has been on foot
this visit (`sinceLanded`, the clock the band lands by, `pirateDelay`) and
whether the band has come ashore (`landed`, so it never lands twice).
-}
type alias Band =
    { pirates : List Vec3
    , heading : Float
    , speed : Float
    , sinceLanded : Float
    , landed : Bool
    }


{-| Where a band comes from: the hostile ship's faction and position, and
the shore point facing it (`landingSite`) the band lands on.
-}
type alias PirateLanding =
    { faction : Faction
    , ship : Vec3
    , shore : Vec3
    }


{-| The band of a fresh visit: nobody ashore yet, the clock at 0.
-}
newBand : Band
newBand =
    { pirates = [], heading = 0, speed = 0, sinceLanded = 0, landed = False }


{-| Seconds the party is on foot before a band lands.
-}
pirateDelay : Float
pirateDelay =
    12


{-| How many pirates a band has.
-}
bandSize : Int
bandSize =
    2


{-| The band's walking pace, a share of the party's `walkSpeed`.
-}
bandPace : Float
bandPace =
    0.8


{-| The band's walking speed (m/s): `bandPace` of `walkSpeed`, 2 m/s.
-}
bandSpeed : Float
bandSpeed =
    bandPace * walkSpeed


{-| How near (m, flat) a pirate must come to the party to catch it.
-}
captureReach : Float
captureReach =
    1.5


{-| Metres between the band's pirates, side by side, as they land.
-}
bandSpacing : Float
bandSpacing =
    0.9


{-| Whether the band lands now: it has not landed this visit, the party is
on foot and has been for `pirateDelay` seconds.
-}
bandDue : Shore -> Band -> Bool
bandDue shore band =
    not band.landed && shore.stage == OnFoot && band.sinceLanded >= pirateDelay


{-| Where a band would land from: of the ships afloat (faction and
position), the nearest the party (flat) of a faction other than the
player's, with the shore point of the island facing it (`landingSite`).
Nothing when no hostile ship is afloat.
-}
pirateLanding : Faction -> Island -> Vec3 -> List ( Faction, Vec3 ) -> Maybe PirateLanding
pirateLanding playerFaction isl party ships =
    ships
        |> List.filter (\( f, _ ) -> f /= playerFaction)
        |> List.sortBy (\( _, pos ) -> flatDistance party pos)
        |> List.head
        |> Maybe.map (\( f, pos ) -> { faction = f, ship = pos, shore = landingSite isl pos })


{-| The band come ashore at a landing's shore point: its `bandSize`
pirates side by side across their heading (`bandSpacing` apart), facing
the party, kept on the island (`walkShare`) on its ground, `landed`.
-}
landBand : Island -> Vec3 -> PirateLanding -> Band -> Band
landBand isl party landing band =
    let
        s =
            Vec3.toRecord landing.shore

        heading =
            headingTowards landing.shore party

        rad =
            degrees heading

        place i =
            let
                off =
                    (toFloat i - 0.5 * toFloat (bandSize - 1)) * bandSpacing
            in
            onGround isl { x = s.x + off * sin rad, z = s.z + off * cos rad }
    in
    { band
        | pirates = List.map place (List.range 0 (bandSize - 1))
        , heading = heading
        , speed = 0
        , landed = True
    }


{-| The band after `dt` seconds of the party's visit. Before it lands,
its clock runs while the party is on foot. Once landed, while the party is
on foot, each pirate walks straight at the party at `bandSpeed` (stopping
on it), kept within `walkShare` of the island's radius, on the island's
ground (`IslandMesh.groundHeight`); while the party lands or returns the
band stands still.
-}
pirateStep : Float -> Island -> Shore -> Band -> Band
pirateStep dt isl shore band =
    if shore.stage /= OnFoot then
        { band | speed = 0 }

    else if not band.landed then
        { band | sinceLanded = band.sinceLanded + dt }

    else
        let
            q =
                Vec3.toRecord shore.position

            stride =
                bandSpeed * dt

            walk pos =
                let
                    p =
                        Vec3.toRecord pos

                    left =
                        sqrt ((q.x - p.x) ^ 2 + (q.z - p.z) ^ 2)
                in
                if left <= stride then
                    onGround isl { x = q.x, z = q.z }

                else
                    onGround isl { x = p.x + (q.x - p.x) / left * stride, z = p.z + (q.z - p.z) / left * stride }

            moved =
                List.map walk band.pirates
        in
        { band
            | sinceLanded = band.sinceLanded + dt
            , pirates = moved
            , heading =
                case band.pirates of
                    lead :: _ ->
                        if flatDistance lead shore.position < 1.0e-9 then
                            band.heading

                        else
                            headingTowards lead shore.position

                    [] ->
                        band.heading
            , speed =
                if List.isEmpty band.pirates then
                    0

                else
                    bandSpeed
        }


{-| Whether the band has caught the party on foot: a pirate of a landed
band within `captureReach` (flat) of it.
-}
captured : Shore -> Band -> Bool
captured shore band =
    band.landed
        && shore.stage
        == OnFoot
        && List.any (\p -> flatDistance p shore.position <= captureReach) band.pirates


{-| The heading (0 along +X, 90 along -Z) from one point to another, flat.
-}
headingTowards : Vec3 -> Vec3 -> Float
headingTowards from to =
    atan2 (Vec3.getZ from - Vec3.getZ to) (Vec3.getX to - Vec3.getX from) * 180 / pi


onGround : Island -> { x : Float, z : Float } -> Vec3
onGround isl p =
    let
        ( cx, cz ) =
            clampToIsland isl p
    in
    vec3 cx (IslandMesh.groundHeight isl cx cz) cz
