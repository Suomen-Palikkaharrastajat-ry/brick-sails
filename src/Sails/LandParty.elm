module Sails.LandParty exposing
    ( Ground
    , Input
    , LandingFacts
    , Obstacle
    , Party(..)
    , Shore
    , Stage(..)
    , aboard
    , canLand
    , groundOf
    , landingReach
    , landingSeconds
    , landingShare
    , landingSite
    , nearestIsland
    , step
    , turnRate
    , walkShare
    , walkSpeed
    )

{-| The land party: three microfigures who row ashore from the anchored
ship to explore an island on foot, and row back.

The party is either `Aboard` the ship or `Ashore` on one island (`Shore`),
where it goes through three stages: `Landing` (stepping out at the
`landingSite`), `OnFoot` (walking about the island) and `Returning` (back to
the landing spot and on board).

A party may land (`canLand`) only while racing, anchored and not wrecked,
next to an island that is not a `Skerry` (bare rock), with the boat within
`landingReach` of the island's shore. It lands on the beach terrace on the
island's side facing the boat, at the same share of the radius as a
treasure chest (`landingShare`).

On foot (`step`) the party walks forward or back along its heading at
`walkSpeed` and turns at `turnRate`, within `walkShare` of the island's
radius from its centre, stepping round the island's larger dressing items
(`groundOf`), on the island's ground (`IslandMesh.groundHeight`). It may
walk once it has stood `landingSeconds` at the landing site.

This module is pure: no rendering, no view.

-}

import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Sails.IslandMesh as IslandMesh
import Sails.Physics as Physics
import Sails.Types exposing (Island, IslandRole(..))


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
landed at (and returns to) and the seconds since it landed.
-}
type alias Shore =
    { island : Int
    , stage : Stage
    , position : Vec3
    , heading : Float
    , speed : Float
    , landingSpot : Vec3
    , sinceLanded : Float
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


{-| Seconds the party stands at the landing site (`Landing`) before it may
walk (`OnFoot`).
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
it waits `landingSeconds` and then is `OnFoot`. On foot it turns (turn
right lowers the heading, as the boat's), walks along its heading (0 along
+X, 90 along -Z), is pushed out of the ground's obstacles, kept within
`walkShare` of the island's radius and set on the ground's height there.
Returning, it stays as it is.
-}
step : Float -> Input -> Ground -> Shore -> Shore
step dt input ground shore =
    let
        since =
            shore.sinceLanded + dt
    in
    case shore.stage of
        Landing ->
            if since >= landingSeconds then
                { shore | sinceLanded = since, stage = OnFoot }

            else
                { shore | sinceLanded = since }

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
            { shore | sinceLanded = since, speed = 0 }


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
