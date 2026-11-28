module Sails.LandParty exposing
    ( Ground
    , Input
    , LandTreasure
    , LandingFacts
    , Obstacle
    , Party(..)
    , Shore
    , Stage(..)
    , aboard
    , canLand
    , collectLandTreasure
    , groundOf
    , landTreasureClearance
    , landTreasureReach
    , landTreasures
    , landXFootprint
    , landXScale
    , landXTiles
    , landingPosition
    , landingReach
    , landingSeconds
    , landingShare
    , landingSite
    , nearestIsland
    , nearestLandTreasure
    , returnSeconds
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
ship's side at `walkSpeed`, `returnSeconds`, then on board: `returned`).

A party may land (`canLand`) only while racing, anchored and not wrecked,
next to an island that is not a `Skerry` (bare rock), with the boat within
`landingReach` of the island's shore. It lands on the beach terrace on the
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
`Sails.Coins.courseTarget`.

This module is pure: no rendering, no view.

-}

import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Random
import Sails.Coins as Coins
import Sails.IslandDressing as Dressing
import Sails.IslandMesh as IslandMesh
import Sails.Physics as Physics
import Sails.Scenery as Scenery
import Sails.Types exposing (CourseProgress, Island, IslandRole(..))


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
`Physics.boatRadius`) the boat may lie for the party to land.
-}
landingReach : Float
landingReach =
    4.0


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
    in
    vec3 (isl.x + ux * isl.radius) (IslandMesh.groundHeight isl isl.radius) (isl.z + uz * isl.radius)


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
    vec3 x (IslandMesh.groundHeight isl (sqrt ((x - isl.x) ^ 2 + (z - isl.z) ^ 2))) z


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


{-| Seconds the returning party still has to walk to the ship's side:
its flat distance to `returnTo` over `walkSpeed`.
-}
returnSeconds : Shore -> Float
returnSeconds shore =
    flatDistance shore.position shore.returnTo / walkSpeed


{-| Whether the returning party has reached the ship's side (and so boards).
-}
returned : Shore -> Bool
returned shore =
    shore.stage == Returning && flatDistance shore.position shore.returnTo <= 1.0e-6


flatDistance : Vec3 -> Vec3 -> Float
flatDistance a b =
    sqrt ((Vec3.getX a - Vec3.getX b) ^ 2 + (Vec3.getZ a - Vec3.getZ b) ^ 2)


{-| The island whose shore is nearest a point, with its index in the list.
-}
nearestIsland : List Island -> Vec3 -> Maybe ( Int, Island )
nearestIsland islands point =
    islands
        |> List.indexedMap Tuple.pair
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

                dist =
                    sqrt ((cx - isl.x) ^ 2 + (cz - isl.z) ^ 2)
            in
            { shore
                | sinceLanded = since
                , heading = heading
                , speed = speed
                , position = vec3 cx (IslandMesh.groundHeight isl dist) cz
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
                , position = vec3 x (IslandMesh.groundHeight isl (sqrt ((x - isl.x) ^ 2 + (z - isl.z) ^ 2))) z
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
its centre, LDraw x and z): the centre, then two out along each diagonal.
`Sails.Render.landX` draws them as 1 x 1 tiles.
-}
landXTiles : List ( Int, Int )
landXTiles =
    [ ( 0, 0 ), ( 1, 1 ), ( 2, 2 ), ( -1, 1 ), ( -2, 2 ), ( 1, -1 ), ( 2, -2 ), ( -1, -1 ), ( -2, -2 ) ]


{-| The scale of a land treasure's X (metres per LDraw unit): half the
islands' brick scale, so the X (100 LDU, 1.75 m across) fits the narrow
grass band of a small treasure isle.
-}
landXScale : Float
landXScale =
    0.5 * Scenery.metersPerLdu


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
outer corner of a diagonal end tile, 50 LDU out on both axes, so
`sqrt 2 * 50 * landXScale` (about 1.24 m). An X keeps this clear of every
dressing item's disc (half its bounding reach, as `groundOf`) and, where the
grass band is wide enough, of both of the band's edges.
-}
landTreasureClearance : Float
landTreasureClearance =
    sqrt 2 * 50 * landXScale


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

        ( rIn, rOut ) =
            Dressing.grassBand isl

        narrow =
            rOut - rIn < 2 * landTreasureClearance

        ( lo, hi ) =
            if narrow then
                ( 0.5 * (rIn + rOut), 0.5 * (rIn + rOut) )

            else
                ( rIn + landTreasureClearance, rOut - landTreasureClearance )

        seed =
            Random.initialSeed (round (isl.x * 64) * 7919 + round (isl.z * 64) * 104729)

        spotGen =
            Random.map2
                (\a u ->
                    let
                        r =
                            sqrt (lo * lo + u * (hi * hi - lo * lo))

                        bearing =
                            if narrow then
                                90 * toFloat (round (a / 90))

                            else
                                a
                    in
                    ( isl.x + r * sin (degrees bearing), isl.z + r * cos (degrees bearing) )
                )
                (Random.float 0 360)
                (Random.float 0 1)

        -- The first spot apart, so the pick below never needs a default.
        ( ( first, rest ), _ ) =
            Random.step (Random.pair spotGen (Random.list (landTreasureTries - 1) spotGen)) seed

        fits ( x, z ) =
            List.all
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

        best =
            List.foldl
                (\p acc ->
                    if score p > score acc then
                        p

                    else
                        acc
                )
                first
                rest
    in
    (first :: rest)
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


{-| The X not yet dug up (not in `found`) nearest a point, flat.
-}
nearestLandTreasure : List LandTreasure -> List Int -> Vec3 -> Maybe LandTreasure
nearestLandTreasure treasures found point =
    treasures
        |> List.filter (\t -> not (List.member t.id found))
        |> List.sortBy (\t -> flatDistance point t.position)
        |> List.head
