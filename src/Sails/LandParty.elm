module Sails.LandParty exposing
    ( LandingFacts
    , Party(..)
    , Shore
    , Stage(..)
    , aboard
    , canLand
    , landingReach
    , landingShare
    , landingSite
    , nearestIsland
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

This module is pure: no rendering, no view.

-}

import Math.Vector3 as Vec3 exposing (Vec3, vec3)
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
