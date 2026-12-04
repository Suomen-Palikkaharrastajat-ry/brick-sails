module Sails.Physics exposing
    ( StepInput
    , angleDiff
    , beachHeight
    , boatDraft
    , boatRadius
    , bumpShips
    , canDropAnchor
    , canRecoverStandardAtSea
    , canRepatriateStandard
    , canSeizeStandard
    , cannonLaunchSpeed
    , cannonPower
    , cannonRange
    , cannonShotVelocity
    , cannonVelocity
    , checkBoatHits
    , checkReefGrounding
    , checkShipHits
    , collideDecor
    , coralReefRadius
    , courseCurrent
    , courseFreeRange
    , courseRoute
    , decorImpact
    , defaultSailLevel
    , dockSeconds
    , dockSpeed
    , driftWith
    , dropAnchorProgress
    , effectiveDraft
    , factionForSlot
    , factionHarbourPoint
    , factionTown
    , findBroadsideTarget
    , fireCannonAt
    , fireCannons
    , fireTowardsFrom
    , flownOn
    , grassHeight
    , harbourAt
    , harbourRadius
    , helmCurve
    , horizontalDistance
    , initProgress
    , initSailingState
    , initStandards
    , isDeepDraft
    , keelBurdenBoat
    , keepInArena
    , muzzleWorld
    , nearestCoursePoint
    , overpower
    , reachedTreasure
    , reefDraftLimit
    , reefsOf
    , rockImpact
    , roughSeaStrain
    , sailDrive
    , sailLevel
    , sailLevels
    , sailLoad
    , sailingArena
    , seaElevation
    , shipVelocity
    , shorePoint
    , shotBearing
    , solidDecorOf
    , stepBoat
    , stepImpacts
    , stepProgress
    , stepProjectiles
    , stepStandards
    , swellHeading
    , treasureReach
    , waterElevation
    , waveScale
    , windFactor
    )

{-| Simple, forgiving arcade sailing for a small toy boat.

The boat always keeps moving. The wind changes how fast it goes: sailing
straight into the wind is slower, a reach across the wind is fastest. The
player sets how much sail is up (`sailLevels`): more sail is faster and heels
more, less sail is slower and steers more easily. In a strong wind too much
sail overpowers the boat (`overpower`), so reefing pays. There is no stall
and no capsizing.

-}

import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Sails.Coins as Coins
import Sails.Types
    exposing
        ( Boat
        , BoatKind(..)
        , Cannonball
        , CombatImpact
        , Course
        , CourseProgress
        , DecorKind(..)
        , Faction(..)
        , Island
        , SailingState
        , StandardState(..)
        , Town
        , Treasure
        , Waypoint
        , Wind
        )



-- COURSE


{-| A point on an island at a compass bearing from its centre, `share` of
its radius out (1 is the water's edge), at sea level.
-}
shorePoint : Island -> Float -> Float -> Vec3
shorePoint island bearing share =
    vec3
        (island.x + sin (degrees bearing) * island.radius * share)
        0
        (island.z + cos (degrees bearing) * island.radius * share)


{-| Height of an island's beach and of the grass above it. `Sails.IslandMesh`
builds each island's stepped brick shell directly to these heights
(`beachHeight` = `0.22 * height - 0.6`, `grassHeight` = `0.58 * height - 0.6`,
and central summit `-0.6 + 0.94 * height`) across the island's true
collision radius.
-}
beachHeight : Island -> Float
beachHeight island =
    0.22 * island.height - 0.6


grassHeight : Island -> Float
grassHeight island =
    0.58 * island.height - 0.6


{-| A harbour, with index `i`, docked on the shore of an island
at a compass bearing from its centre: `harbourOffshore` off the beach, just
outside the rock the boat bumps into (`boatRadius` off the shore, see
`pushOutOfIsland`). With the brake assist the boat stops a few metres short
of the harbour's centre, out in open water, and moors alongside the pier.
-}
harbour : Int -> Island -> Float -> Waypoint
harbour i island bearing =
    { index = i
    , position = shorePoint island bearing ((island.radius + harbourOffshore) / island.radius)
    , radius = harbourRadius
    }


{-| How far off an island's shore its harbours lie, in metres.
-}
harbourOffshore : Float
harbourOffshore =
    3.0


{-| How close to a harbour's centre the boat must be to dock there.
-}
harbourRadius : Float
harbourRadius =
    10.0


{-| The boat docks only at this speed or slower, in m/s.
-}
dockSpeed : Float
dockSpeed =
    2.0


{-| Seconds the boat must stay moored, slow and inside the harbour's
radius, to dock. Time spent too fast pauses the count; leaving the radius
starts it again.
-}
dockSeconds : Float
dockSeconds =
    1.0


initSailingState : Course -> SailingState
initSailingState course =
    { position = course.startPosition
    , heading = course.startHeading
    , speed = 0
    , steer = 0
    , sailPower = windFactor course.wind course.startHeading
    , sailAngle = 0
    , heel = 0
    , pitch = 0
    , bumped = False
    , sail = 1
    , carriedStandard = Nothing
    }


initProgress : Course -> CourseProgress
initProgress _ =
    { harboursVisited = []
    , elapsedSeconds = 0
    , shipsSunk = 0
    , treasureFound = []
    , landFound = []
    , coins = 0
    , berthSeconds = 0
    }



-- WATER


{-| Swell height at (x, z) and time t, in metres, in normal weather.
Must match the vertex shader in `Sails.OceanShader`.
-}
waterElevation : Float -> Float -> Float -> Float
waterElevation =
    seaElevation 1


{-| Swell height at (x, z) and time t for a sea state, in metres.

The sea is two crossing swells, grouped into wave sets: every 150 m a group
of waves up to half again as high rolls through (`waveSet`). `sea` scales
the swells: 1 is normal weather (the swell between sets is the game's
original gentle sea), below 1 a glassy calm, above 1 a storm sea, which
also raises a long storm swell of its own.

Must match `seaHeight` in the shaders of `Sails.OceanShader`.

-}
seaElevation : Float -> Float -> Float -> Float -> Float
seaElevation sea x z t =
    let
        k1 =
            2.0 * pi / 36.0

        k2 =
            2.0 * pi / 22.0

        k0 =
            2.0 * pi / 64.0
    in
    sea
        * waveSet x z t
        * (0.22
            * sin (k1 * (z * 0.9 + x * 0.4) - k1 * 3.0 * t)
            + 0.1
            * sin (k2 * (x * 0.8 - z * 0.5) - k2 * 2.4 * t)
          )
        + stormSwell sea
        * sin (k0 * (x * 0.3 + z * 0.95) - k0 * 4.2 * t)


{-| Height of the long storm swell: none up to normal weather.
-}
stormSwell : Float -> Float
stormSwell sea =
    0.45 * max 0 (sea - 1)


{-| Wave-set envelope at (x, z, t): 1 between sets, up to 1.5 in a set.
Sets travel with the main swell at half its speed, as wave groups do.
-}
waveSet : Float -> Float -> Float -> Float
waveSet x z t =
    let
        kg =
            2.0 * pi / 150.0
    in
    1 + 0.5 * (max 0 (sin (kg * (z * 0.9 + x * 0.4) - kg * 1.5 * t)) ^ 4)


{-| How big the waves are at (x, z, t) compared with the swell of normal
weather between sets: the sea state times the wave-set envelope.
-}
waveScale : Float -> Float -> Float -> Float -> Float
waveScale sea x z t =
    sea * waveSet x z t + stormSwell sea / 0.32


{-| Compass heading the main swell travels towards (from its wave vector,
0.4 x + 0.9 z).
-}
swellHeading : Float
swellHeading =
    atan2 0.4 0.9 * 180 / pi



-- SAILING


{-| Signed smallest difference a - b in degrees, in (-180, 180].
-}
angleDiff : Float -> Float -> Float
angleDiff a b =
    let
        d =
            a - b - 360.0 * toFloat (floor ((a - b + 180.0) / 360.0))
    in
    d


smoothstep : Float -> Float -> Float -> Float
smoothstep e0 e1 x =
    let
        t =
            clamp 0 1 ((x - e0) / (e1 - e0))
    in
    t * t * (3 - 2 * t)


{-| How well the wind fills the sail on a heading: 0.65 straight into the
wind, 1.0 across it, a little less dead downwind. Never zero, so the boat
never stops.
-}
windFactor : Wind -> Float -> Float
windFactor wind heading =
    let
        from =
            wind.direction + 180.0

        offWind =
            abs (angleDiff heading from)
    in
    0.65 + 0.35 * smoothstep 25 95 offWind - 0.12 * smoothstep 140 180 offWind


{-| One fixed step of input.

  - `steer`: -1 (left) .. 1 (right).
  - `throttle`: 1 while racing, 0 while held at the start line.
  - `sea`: sea state (see `seaElevation`), 1 in normal weather.
  - `sail`: the sail area the player has set (see `sailLevels`), 1 for
    full sail.

-}
type alias StepInput =
    { dt : Float
    , time : Float
    , steer : Float
    , throttle : Float
    , sea : Float
    , sail : Float
    }



-- SAILS


{-| The sail settings the player steps through, from lowered to every sail
up, with the share of full sail each sets. "Full" is the game's tuned
sailing and the level a race starts at.
-}
sailLevels : List ( String, Float )
sailLevels =
    [ ( "Down", 0 )
    , ( "Storm", 0.35 )
    , ( "Reefed", 0.65 )
    , ( "Full", 1.0 )
    , ( "Press", 1.2 )
    ]


{-| Index of "Full" in `sailLevels`.
-}
defaultSailLevel : Int
defaultSailLevel =
    3


{-| Name and area of a sail level, clamped to the levels there are.
-}
sailLevel : Int -> ( String, Float )
sailLevel i =
    List.drop (clamp 0 (List.length sailLevels - 1) i) sailLevels
        |> List.head
        |> Maybe.withDefault ( "Full", 1.0 )


{-| The wind speed the boats are tuned for: the course wind.
-}
referenceWind : Float
referenceWind =
    7.0


{-| How hard the wind presses on the sail set: 1 for full sail in the
course wind. It grows with the sail area and the square of the wind speed.
-}
sailLoad : Float -> Wind -> Float
sailLoad area wind =
    (max 0 area ^ 1.5) * ((wind.speed / referenceWind) ^ 2)


{-| How far the sail is overpowered: 0 until the load passes 1.25 (full
sail stays clean in the course wind and in light gusts). An overpowered
boat heels hard, loses speed, turns sluggishly and rounds up into the wind.
Reefing brings it back.
-}
overpower : Float -> Wind -> Float
overpower area wind =
    max 0 (sailLoad area wind - 1.25)


{-| Drive of the sail set, as a share of full sail in the course wind:
more sail and more wind drive harder, an overpowered sail spills it.
Bare poles still drift along at 15 %.
-}
sailDrive : Float -> Wind -> Float
sailDrive area wind =
    (0.15 + 0.85 * (max 0 area ^ 0.7))
        * sqrt (clamp 0.3 2.5 (wind.speed / referenceWind))
        / (1 + 0.35 * overpower area wind)


{-| Helm response of the sail set: less sail steers more easily (up to 50 %
quicker with the sails down), pressing on with extra sail and an
overpowered rig turn wider.
-}
sailHelm : Float -> Wind -> Float
sailHelm area wind =
    (1 + 0.5 * (1 - clamp 0 1 area))
        * (1 - 0.6 * max 0 (area - 1))
        / (1 + 0.3 * overpower area wind)


{-| Speed lost sailing into the swell, as a share of the speed: none in
normal weather between wave sets, growing with the waves above that.
Following seas cost nothing.
-}
headSeaLoss : Float -> Float -> Float
headSeaLoss scale heading =
    let
        headOn =
            max 0 -(cos (degrees (heading - swellHeading)))
    in
    clamp 0 0.25 (0.06 * headOn * max 0 (scale - 1))


{-| Keel burden handling modifier when carrying a faction standard:
top speed reduced by 18% (0.82x), acceleration and turn rate reduced by 25% (0.75x).
-}
keelBurdenBoat : SailingState -> Boat -> Boat
keelBurdenBoat state boat =
    case state.carriedStandard of
        Just _ ->
            { boat
                | topSpeed = boat.topSpeed * 0.82
                , turnRate = boat.turnRate * 0.75
                , acceleration = boat.acceleration * 0.75
            }

        Nothing ->
            boat


{-| Advance the boat one step. `wind` is the wind blowing now (the course
wind in fair weather, see `Sails.Weather`).
-}
stepBoat : StepInput -> Wind -> Boat -> List Island -> SailingState -> SailingState
stepBoat input wind rawBoat islands state =
    let
        boat =
            keelBurdenBoat state rawBoat

        dt =
            clamp 0.001 0.05 input.dt

        steer =
            easeHelm dt (clamp -1 1 input.steer) state.steer

        speedRatio =
            clamp 0 1 (state.speed / boat.topSpeed)

        -- Hoisting or lowering takes a second or two.
        sail =
            state.sail + (clamp 0 1.2 input.sail - state.sail) * min 1 (dt * 1.6)

        over =
            overpower sail wind

        -- An overpowered boat rounds up: the helm is pulled towards the wind.
        roundUp =
            roundUpRate * over * sin (degrees (angleDiff (wind.direction + 180) state.heading))

        -- Steering right lowers the heading (screen right in the follow camera).
        heading =
            normalize
                (state.heading
                    - turnRateAt boat speedRatio
                    * sailHelm sail wind
                    * helmCurve steer
                    * dt
                    + roundUp
                    * dt
                )

        power =
            windFactor wind heading

        p =
            Vec3.toRecord state.position

        waves =
            waveScale input.sea p.x p.z input.time

        targetSpeed =
            input.throttle
                * boat.topSpeed
                * power
                * sailDrive sail wind
                * (1 - 0.12 * abs steer)
                * (1 - headSeaLoss waves heading)
                |> min (1.3 * boat.topSpeed)

        speed =
            state.speed + (targetSpeed - state.speed) * min 1 (dt * accelerationAt boat speedRatio)

        rad =
            degrees heading

        movedX =
            p.x + sin rad * speed * dt

        movedZ =
            p.z + cos rad * speed * dt

        ( bx, bz, bumped ) =
            List.foldl pushOutOfIsland ( movedX, movedZ, False ) islands

        finalSpeed =
            if bumped then
                speed * 0.6

            else
                speed

        water =
            \dx dz -> seaElevation input.sea (bx + dx) (bz + dz) input.time

        y =
            water 0 0

        -- The hull follows the slope of the water under it: bow and stern
        -- samples pitch it, port and starboard samples roll it.
        fore =
            ( sin rad * halfLength, cos rad * halfLength )

        side =
            ( cos rad * halfBeam, -(sin rad) * halfBeam )

        slopeAngle ( dx, dz ) span =
            atan ((water dx dz - water -dx -dz) / (2 * span)) * 180 / pi

        wavePitch =
            slopeAngle fore halfLength

        waveRoll =
            -(slopeAngle side halfBeam)

        -- Boom swings out to the side away from the wind.
        windSide =
            angleDiff (wind.direction + 180) heading

        sailAngle =
            if windSide > 0 then
                20 + 50 * smoothstep 30 170 (abs windSide)

            else
                -(20 + 50 * smoothstep 30 170 (abs windSide))

        -- Sail pressed past its load heels the boat away from the wind.
        windHeel =
            let
                h =
                    max 0 (sailLoad sail wind - 1)
            in
            (if windSide > 0 then
                -1

             else
                1
            )
                * 28
                * h
                / (1 + h)

        heelTarget =
            steer * 14 * speedRatio + waveRoll + windHeel
    in
    { position = vec3 bx y bz
    , heading = heading
    , speed = finalSpeed
    , steer = steer
    , sailPower = power
    , sailAngle = state.sailAngle + (sailAngle - state.sailAngle) * min 1 (dt * 4)
    , heel = state.heel + (heelTarget - state.heel) * min 1 (dt * 5)
    , pitch = 2.5 * sin (input.time * 2.1) * (0.4 + 0.6 * speedRatio) + wavePitch
    , bumped = bumped
    , sail = sail
    , carriedStandard = state.carriedStandard
    }



-- CONTROL RESPONSE


{-| How fast the helm follows the player's input, per second, while
putting it over (`helmAttack`) and while easing it back or reversing it
(`helmRelease`). The helm goes over gently and comes back quickly, so a
turn stops when the player lets go instead of carrying on past the course
they wanted (no overshoot on a tack).
-}
helmAttack : Float
helmAttack =
    5.0


helmRelease : Float
helmRelease =
    10.0


{-| Move the helm one step towards the input (see `helmAttack`).
-}
easeHelm : Float -> Float -> Float -> Float
easeHelm dt input current =
    let
        rate =
            if abs input < abs current || input * current < 0 then
                helmRelease

            else
                helmAttack
    in
    current + (input - current) * min 1 (dt * rate)


{-| Turn response to the helm: soft near the middle, so small tilts and
taps make small corrections, full at full helm. Odd: steering left and
right are mirror images.
-}
helmCurve : Float -> Float
helmCurve s =
    let
        a =
            clamp 0 1 (abs s)
    in
    (if s < 0 then
        -1

     else
        1
    )
        * (0.4 * a + 0.6 * a * a)


{-| Share of a boat's `turnRate` used at full helm. The built-in boats'
rates (60 to 130 degrees per second) are their relative agility; at full
rate the boat spun round faster than a player can follow on a phone.
-}
helmGain : Float
helmGain =
    0.7


{-| Degrees per second the boat turns at full helm at a share of its top
speed: it keeps two thirds of its steering from a standstill, so it can be
pointed at the first harbour right after the start.
-}
turnRateAt : Boat -> Float -> Float
turnRateAt boat speedRatio =
    boat.turnRate * helmGain * (0.65 + 0.35 * clamp 0 1 speedRatio)


{-| Rate (1/s) the speed closes on its target: twice the boat's
`acceleration` from a standstill, easing to its own value at top speed,
so the boat gets going quickly off the line and after a bump.
-}
accelerationAt : Boat -> Float -> Float
accelerationAt boat speedRatio =
    boat.acceleration * (2 - clamp 0 1 speedRatio)


{-| Degrees per second an overpowered boat rounds up, per unit of
`overpower`: a gust slews the bow gently, it does not spin the boat.
-}
roundUpRate : Float
roundUpRate =
    2.5


{-| Half the hull length and beam, where the water is sampled for pitch and
roll.
-}
halfLength : Float
halfLength =
    2.2


halfBeam : Float
halfBeam =
    1.1


normalize : Float -> Float
normalize h =
    h - 360.0 * toFloat (floor (h / 360.0))


{-| Radius (m) of the player's boat for bumping off islands and ships.
-}
boatRadius : Float
boatRadius =
    2.0


pushOutOfIsland : Island -> ( Float, Float, Bool ) -> ( Float, Float, Bool )
pushOutOfIsland island state =
    pushOutCircle { x = island.x, z = island.z, radius = island.radius } state


pushOutCircle : { a | x : Float, z : Float, radius : Float } -> ( Float, Float, Bool ) -> ( Float, Float, Bool )
pushOutCircle obs ( x, z, bumped ) =
    let
        dx =
            x - obs.x

        dz =
            z - obs.z

        d =
            sqrt (dx * dx + dz * dz)

        minD =
            obs.radius + boatRadius
    in
    if d < minD && d > 0.001 then
        ( obs.x + dx / d * minD, obs.z + dz / d * minD, True )

    else
        ( x, z, bumped )


{-| The navigable sea circle for a course: at least `arena.radius`, and
expanded if needed so every island has 35 m of open water outside its outer
shore before reaching the border.
-}
sailingArena : { x : Float, z : Float, radius : Float } -> List Island -> { x : Float, z : Float, radius : Float }
sailingArena arena islands =
    let
        maxEdge =
            List.foldl
                (\isl acc ->
                    let
                        dx =
                            isl.x - arena.x

                        dz =
                            isl.z - arena.z
                    in
                    max acc (sqrt (dx * dx + dz * dz) + isl.radius)
                )
                0
                islands
    in
    { x = arena.x, z = arena.z, radius = max arena.radius (maxEdge + 35) }


{-| Keep the boat inside the course's circle of sea (`Course.arena`): within
the outer 25 m margin it softly turns the bow back toward open water so the
border guides the ship around naturally; if anything still crosses the outer
edge it clamps there.
-}
keepInArena : Float -> { x : Float, z : Float, radius : Float } -> SailingState -> SailingState
keepInArena dt arena state =
    let
        p =
            Vec3.toRecord state.position

        dx =
            p.x - arena.x

        dz =
            p.z - arena.z

        d =
            sqrt (dx * dx + dz * dz)

        softMargin =
            25.0

        softStart =
            arena.radius - softMargin
    in
    if d <= softStart || d <= 0.001 then
        state

    else
        let
            depth =
                clamp 0 1 ((d - softStart) / softMargin)

            rad =
                degrees state.heading

            outwardDot =
                (dx * sin rad + dz * cos rad) / d

            outwardFactor =
                clamp 0 1 ((outwardDot + 0.2) / 0.5)

            inwardHeading =
                atan2 -dx -dz * 180 / pi

            diff =
                angleDiff inwardHeading state.heading

            maxTurn =
                95 * depth * depth * outwardFactor * max 0 dt

            nextHeading =
                normalize (state.heading + clamp -maxTurn maxTurn diff)

            clampedPosition =
                if d > arena.radius then
                    vec3 (arena.x + dx / d * arena.radius) p.y (arena.z + dz / d * arena.radius)

                else
                    state.position

            bumped =
                state.bumped || d > arena.radius
        in
        { state
            | position = clampedPosition
            , heading = nextHeading
            , bumped = bumped
        }



-- COURSE RECOVERY


{-| The route the course follows: the start, then every harbour in order.
-}
courseRoute : Course -> List Vec3
courseRoute course =
    course.startPosition :: List.map .position course.waypoints


{-| Distance in metres from the route the boat may wander freely, before
the current starts carrying it back: far enough for a wide rounding or the
detour to the treasure.
-}
courseFreeRange : Float
courseFreeRange =
    45.0


{-| The nearest point on the route (any leg, and the leg back from the
finish to the start) to a position, and how far away it is.
-}
nearestCoursePoint : List Vec3 -> Vec3 -> Maybe { point : Vec3, distance : Float }
nearestCoursePoint route position =
    let
        p =
            Vec3.toRecord position

        legs =
            case route of
                first :: rest ->
                    List.map2 Tuple.pair route (rest ++ [ first ])

                [] ->
                    []

        onLeg ( a, b ) =
            let
                ra =
                    Vec3.toRecord a

                rb =
                    Vec3.toRecord b

                ex =
                    rb.x - ra.x

                ez =
                    rb.z - ra.z

                len2 =
                    ex * ex + ez * ez

                t =
                    if len2 < 1.0e-6 then
                        0

                    else
                        clamp 0 1 (((p.x - ra.x) * ex + (p.z - ra.z) * ez) / len2)

                cx =
                    ra.x + ex * t

                cz =
                    ra.z + ez * t
            in
            { point = vec3 cx 0 cz, distance = sqrt ((p.x - cx) ^ 2 + (p.z - cz) ^ 2) }
    in
    (case legs of
        [] ->
            List.map (\a -> onLeg ( a, a )) route

        _ ->
            List.map onLeg legs
    )
        |> List.sortBy .distance
        |> List.head


{-| The current that carries a boat that strayed from the route back to
it, as a velocity (x, z) in m/s: none within `courseFreeRange`, then
0.5 m/s growing over the next 40 m to 3 m/s, a third of a boat's top
speed. It
only moves the boat; the player still steers and sails, and can sail
against it.
-}
courseCurrent : List Vec3 -> Vec3 -> ( Float, Float )
courseCurrent route position =
    case nearestCoursePoint route position of
        Just near ->
            let
                excess =
                    near.distance - courseFreeRange
            in
            if excess <= 0 || near.distance < 0.001 then
                ( 0, 0 )

            else
                let
                    strength =
                        0.5 + 2.5 * clamp 0 1 (excess / 40)

                    p =
                        Vec3.toRecord position

                    c =
                        Vec3.toRecord near.point
                in
                ( (c.x - p.x) / near.distance * strength, (c.z - p.z) / near.distance * strength )

        Nothing ->
            ( 0, 0 )


{-| Move the boat with a current (x, z, in m/s) for a step, keeping it
on the water's surface height it already has.
-}
driftWith : Float -> ( Float, Float ) -> SailingState -> SailingState
driftWith dt ( vx, vz ) state =
    if vx == 0 && vz == 0 then
        state

    else
        let
            p =
                Vec3.toRecord state.position
        in
        { state | position = vec3 (p.x + vx * dt) p.y (p.z + vz * dt) }



-- HAZARDS


{-| How hard the boat struck rock this step, in m/s: its speed into the
island's shore (the part of the speed towards the island's centre), when it
has just touched an island it was not touching the step before. Scraping
along a shore after the first knock counts as nothing.
-}
rockImpact : List Island -> SailingState -> SailingState -> Maybe Float
rockImpact islands before after =
    circleImpact (List.map (\i -> { x = i.x, z = i.z, radius = i.radius }) islands) before after


circleImpact : List { a | x : Float, z : Float, radius : Float } -> SailingState -> SailingState -> Maybe Float
circleImpact obstacles before after =
    let
        touching state obs =
            let
                p =
                    Vec3.toRecord state.position
            in
            sqrt ((p.x - obs.x) ^ 2 + (p.z - obs.z) ^ 2) <= obs.radius + boatRadius + 0.05

        struck =
            List.filter (\i -> touching after i && not (before.bumped && touching before i)) obstacles
                |> List.head
    in
    case struck of
        Just obs ->
            let
                p =
                    Vec3.toRecord before.position

                dx =
                    obs.x - p.x

                dz =
                    obs.z - p.z

                d =
                    max 0.001 (sqrt (dx * dx + dz * dz))

                rad =
                    degrees before.heading

                closing =
                    (sin rad * dx + cos rad * dz) / d
            in
            Just (before.speed * clamp 0 1 closing)

        Nothing ->
            Nothing


{-| Solid sea-arch stone pillars (`SeaArch`, two pillars at local `±2.8 m`)
and sunken `Wreck` hulls from `course.decor`.
-}
solidDecorOf : Course -> List { x : Float, z : Float, radius : Float }
solidDecorOf course =
    List.concatMap
        (\d ->
            case d.kind of
                SeaArch ->
                    let
                        c =
                            cos d.yaw

                        s =
                            sin d.yaw

                        offset =
                            2.8
                    in
                    [ { x = d.x - offset * c, z = d.z + offset * s, radius = 1.2 }
                    , { x = d.x + offset * c, z = d.z - offset * s, radius = 1.2 }
                    ]

                Wreck ->
                    [ { x = d.x, z = d.z, radius = 2.5 } ]

                Reef ->
                    []
        )
        course.decor


{-| Push a ship out of solid sea-arch pillars and sunken wrecks, damping speed
and marking `bumped` when a collision occurs.
-}
collideDecor : List { x : Float, z : Float, radius : Float } -> SailingState -> SailingState
collideDecor obstacles ship =
    let
        p =
            Vec3.toRecord ship.position

        ( nx, nz, hit ) =
            List.foldl pushOutCircle ( p.x, p.z, False ) obstacles
    in
    if hit then
        { ship | position = vec3 nx p.y nz, speed = ship.speed * 0.4, bumped = True }

    else
        ship


{-| Closing speed (m/s) when a ship newly strikes a sea-arch pillar or wreck.
-}
decorImpact : List { x : Float, z : Float, radius : Float } -> SailingState -> SailingState -> Maybe Float
decorImpact =
    circleImpact


{-| How hard a rough sea is pounding the hull, 0 and up: nothing until the
waves are two and a half times the normal swell (a strong squall or a
thunderstorm), then more for bigger waves, for sailing into them rather than
across or away, and for sailing fast.
-}
roughSeaStrain : Float -> Float -> Boat -> SailingState -> Float
roughSeaStrain sea time boat state =
    let
        p =
            Vec3.toRecord state.position

        waves =
            waveScale sea p.x p.z time

        headOn =
            max 0 -(cos (degrees (state.heading - swellHeading)))
    in
    max 0 (waves - 2.5) * headOn * clamp 0 1 (state.speed / max 0.1 boat.topSpeed)



-- PROGRESS


{-| Find any harbour (visited or unvisited) whose radius contains the boat.
-}
harbourAt : Course -> SailingState -> Maybe Waypoint
harbourAt course state =
    course.waypoints
        |> List.filter (\wp -> horizontalDistance state.position wp.position <= wp.radius)
        |> List.head


{-| Any harbour in `waypoints` whose radius contains the boat, visited or not.
-}
waypointInReach : List Waypoint -> SailingState -> Maybe Waypoint
waypointInReach waypoints state =
    waypoints
        |> List.filter (\wp -> horizontalDistance state.position wp.position <= wp.radius)
        |> List.head


{-| Find an unvisited harbour whose radius contains the boat.
-}
unvisitedHarbourAt : SailingState -> List Waypoint -> CourseProgress -> Maybe Waypoint
unvisitedHarbourAt state waypoints progress =
    waypoints
        |> List.filter (\wp -> not (List.member wp.index progress.harboursVisited))
        |> List.filter (\wp -> horizontalDistance state.position wp.position <= wp.radius)
        |> List.head


{-| Count time and dock at any unvisited harbour. The boat docks once it has
been inside a harbour's radius at `dockSpeed` or slower for `dockSeconds`
in all: sailing too fast inside the radius pauses the count, leaving the
radius starts it again. Docking earns `Sails.Coins.harbourDocked` coins.
Returns the index of the harbour just docked at, if any.
-}
stepProgress : Float -> SailingState -> List Waypoint -> CourseProgress -> ( CourseProgress, Maybe Int )
stepProgress dt state waypoints progress =
    let
        elapsed =
            progress.elapsedSeconds + dt

        ticked =
            { progress | elapsedSeconds = elapsed }
    in
    case unvisitedHarbourAt state waypoints progress of
        Just wp ->
            if state.speed > dockSpeed then
                ( ticked, Nothing )

            else
                let
                    berthed =
                        progress.berthSeconds + dt
                in
                if berthed >= dockSeconds then
                    ( { ticked
                        | harboursVisited = progress.harboursVisited ++ [ wp.index ]
                        , berthSeconds = 0
                        , coins = progress.coins + Coins.harbourDocked
                      }
                    , Just wp.index
                    )

                else
                    ( { ticked | berthSeconds = berthed }, Nothing )

        Nothing ->
            ( { ticked | berthSeconds = 0 }, Nothing )


{-| Whether the boat is in position to drop anchor and moor at an unvisited
harbour: inside the harbour radius and travelling at dock speed or slower.
-}
canDropAnchor : List Waypoint -> CourseProgress -> SailingState -> Bool
canDropAnchor waypoints progress state =
    case waypointInReach waypoints state of
        Just _ ->
            state.speed <= dockSpeed

        Nothing ->
            False


{-| Drop anchor at a harbour in reach. At an unvisited harbour it moors
immediately, records the visit and earns the harbour's coins
(`Sails.Coins.harbourDocked`), returning its index. A harbour can be
revisited: anchoring there again moors the boat but earns and records
nothing, so the result is `Nothing`.
-}
dropAnchorProgress : List Waypoint -> SailingState -> CourseProgress -> ( CourseProgress, Maybe Int )
dropAnchorProgress waypoints state progress =
    case unvisitedHarbourAt state waypoints progress of
        Just wp ->
            ( { progress
                | harboursVisited = progress.harboursVisited ++ [ wp.index ]
                , berthSeconds = 0
                , coins = progress.coins + Coins.harbourDocked
              }
            , Just wp.index
            )

        Nothing ->
            ( progress, Nothing )


horizontalDistance : Vec3 -> Vec3 -> Float
horizontalDistance a b =
    let
        pa =
            Vec3.toRecord a

        pb =
            Vec3.toRecord b
    in
    sqrt ((pa.x - pb.x) ^ 2 + (pa.z - pb.z) ^ 2)


{-| How close the boat must sail to a chest to take it aboard.
-}
treasureReach : Float
treasureReach =
    7.0


{-| Treasure the boat is close enough to collect now, leaving out what is
already found.
-}
reachedTreasure : SailingState -> List Treasure -> List Int -> List Treasure
reachedTreasure state treasures found =
    List.filter
        (\t -> not (List.member t.id found) && horizontalDistance state.position t.position <= treasureReach)
        treasures



-- CANNONS


{-| Ships further than this are out of the cannons' reach.
-}
cannonRange : Float
cannonRange =
    34.0


muzzleSpeed : Float
muzzleSpeed =
    26.0


gravity : Float
gravity =
    9.81


{-| Find the nearest broadside target in range and arc (port or starboard).
Returns (distance, position, sideSign) where sideSign is +1 for starboard, -1 for port.
-}
findBroadsideTarget : SailingState -> List Vec3 -> Maybe ( Float, Vec3, Float )
findBroadsideTarget state aimPoints =
    let
        origin =
            Vec3.add state.position (vec3 0 1.0 0)

        o =
            Vec3.toRecord origin

        headingRad =
            degrees state.heading

        fwdX =
            sin headingRad

        fwdZ =
            cos headingRad

        rightX =
            cos headingRad

        rightZ =
            0 - sin headingRad

        scorePoint aim =
            let
                a =
                    Vec3.toRecord aim

                dx =
                    a.x - o.x

                dz =
                    a.z - o.z

                dist =
                    sqrt (dx * dx + dz * dz)
            in
            if dist > 2.0 && dist <= cannonRange then
                let
                    dotRight =
                        (dx * rightX + dz * rightZ) / dist
                in
                if abs dotRight >= 0.4 then
                    let
                        sideSign =
                            if dotRight > 0 then
                                1.0

                            else
                                -1.0
                    in
                    Just ( dist, aim, sideSign )

                else
                    Nothing

            else
                Nothing
    in
    aimPoints
        |> List.filterMap scorePoint
        |> List.sortBy (\( d, _, _ ) -> d)
        |> List.head


{-| One ball lobbed from `origin` so it lands on `aim`.
-}
lobFrom : Vec3 -> Int -> Vec3 -> Int -> Cannonball
lobFrom origin slot aim id =
    let
        o =
            Vec3.toRecord origin

        a =
            Vec3.toRecord aim

        dx =
            a.x - o.x

        dz =
            a.z - o.z

        d =
            max 1.0 (sqrt (dx * dx + dz * dz))

        t =
            max 0.25 (d / muzzleSpeed)

        vy =
            (a.y + 0.6 - o.y + 0.5 * gravity * t * t) / t
    in
    { id = id
    , sourceSlot = slot
    , position = origin
    , velocity = vec3 (dx / t) vy (dz / t)
    , age = 0
    }


{-| Fire. If something is within range, one ball is lobbed straight at the
nearest one (it will hit if the target stays put). Otherwise a broadside
goes out to both sides for the splash.
-}
fireCannons : Int -> SailingState -> List Vec3 -> Int -> List Cannonball
fireCannons slot state aimPoints startId =
    let
        origin =
            Vec3.add state.position (vec3 0 1.0 0)

        nearest =
            aimPoints
                |> List.map (\p -> ( horizontalDistance origin p, p ))
                |> List.filter (\( d, _ ) -> d <= cannonRange && d > 1.5)
                |> List.sortBy Tuple.first
                |> List.head
    in
    case nearest of
        Just ( d, aim ) ->
            let
                o =
                    Vec3.toRecord origin

                a =
                    Vec3.toRecord aim

                t =
                    max 0.25 (d / muzzleSpeed)

                vy =
                    (a.y + 0.6 - o.y + 0.5 * gravity * t * t) / t
            in
            [ { id = startId
              , sourceSlot = slot
              , position = origin
              , velocity = vec3 ((a.x - o.x) / t) vy ((a.z - o.z) / t)
              , age = 0
              }
            ]

        Nothing ->
            let
                rad =
                    degrees state.heading

                side sign =
                    vec3 (sign * cos rad * 18) 5 (sign * -(sin rad) * 18)
            in
            [ { id = startId, sourceSlot = slot, position = origin, velocity = side 1, age = 0 }
            , { id = startId + 1, sourceSlot = slot, position = origin, velocity = side -1, age = 0 }
            ]


{-| A cannon muzzle (see `Sails.ShipMesh.Muzzle`) in world space: the boat
point turned by the heading about the hull centre and moved to the boat's
position, as `Sails.Render` places the hull (heel and pitch are left out).
-}
muzzleWorld : SailingState -> { a | position : Vec3 } -> Vec3
muzzleWorld state muzzle =
    let
        m =
            Vec3.toRecord muzzle.position

        rad =
            degrees state.heading
    in
    Vec3.add state.position
        (vec3 (m.x * cos rad + m.z * sin rad) m.y (m.z * cos rad - m.x * sin rad))


{-| Fire towards a specific world-space aim direction (from tap or click on the sea).
Determines whether port or starboard broadside is closer to the tapped direction,
computes the optimal heading for the ship to align its broadside with the shot,
and returns the fired balls, the camera focus bias, and the target ship heading.
With a target near the line of fire, the ball is lobbed straight at it and the
ship turns to bring that broadside round. Otherwise the ball leaves at 90
degrees to the current heading on the tapped side, and the returned heading is
the current one, so the ship holds its course and the hull stays square to
the ball in flight.

`muzzles` are the ship's built cannons' muzzles in boat space
(`Sails.ShipMesh.cannons`). The ball leaves from the muzzle on the side it is
fired to that is nearest the middle of the hull fore and aft, in world space
(see `muzzleWorld`); a targeted lob is aimed from that muzzle. With no muzzle
on that side (or no cannons at all) it leaves from the hull centre.

-}
fireTowardsFrom : List { a | position : Vec3, side : Float } -> Int -> SailingState -> Vec3 -> List Vec3 -> Int -> ( List Cannonball, Float, Float )
fireTowardsFrom muzzles slot state aimVec aimPoints startId =
    let
        origin =
            Vec3.add state.position (vec3 0 1.0 0)

        muzzleOn side =
            muzzles
                |> List.filter (\mz -> mz.side == side)
                |> List.sortBy (\mz -> abs (Vec3.getZ mz.position))
                |> List.head
                |> Maybe.map (muzzleWorld state)
                |> Maybe.withDefault origin

        sideOf p =
            let
                pr =
                    Vec3.toRecord p

                rad =
                    degrees state.heading
            in
            if (pr.x - o.x) * cos rad - (pr.z - o.z) * sin rad >= 0 then
                1.0

            else
                -1.0

        o =
            Vec3.toRecord origin

        av =
            Vec3.toRecord aimVec

        dirX =
            av.x

        dirZ =
            av.z

        dirLen =
            sqrt (dirX * dirX + dirZ * dirZ)

        ( unitX, unitZ ) =
            if dirLen > 0.001 then
                ( dirX / dirLen, dirZ / dirLen )

            else
                ( sin (degrees state.heading), cos (degrees state.heading) )

        tapAngleDeg =
            atan2 unitX unitZ * 180.0 / pi

        -- Angle of tap relative to ship heading: [-180, 180)
        rawRel =
            tapAngleDeg - state.heading

        relAngle =
            rawRel - 360.0 * toFloat (floor ((rawRel + 180.0) / 360.0))

        sideSign =
            if relAngle >= 0 then
                1.0

            else
                -1.0

        -- Side cannons face heading + 90 (starboard) or heading - 90 (port).
        -- To face tapAngleDeg with that broadside, ship heading should be:
        targetHeading =
            if sideSign > 0 then
                tapAngleDeg - 90.0

            else
                tapAngleDeg + 90.0

        -- Camera focus bias: smoothly pivot camera to look along the broadside firing direction
        camBias =
            sideSign * clamp 40.0 65.0 (abs relAngle)

        -- Check if there is a ship to aim at (a pirate, the ghost ship, a rival) near the tapped direction
        isNearAim p =
            let
                pr =
                    Vec3.toRecord p

                dx =
                    pr.x - o.x

                dz =
                    pr.z - o.z

                d =
                    sqrt (dx * dx + dz * dz)
            in
            if d > 1.5 && d <= cannonRange then
                let
                    dot =
                        (dx * unitX + dz * unitZ) / d
                in
                dot > 0.65

            else
                False

        targetInDirection =
            aimPoints
                |> List.filter isNearAim
                |> List.map (\p -> ( horizontalDistance origin p, p ))
                |> List.sortBy Tuple.first
                |> List.head
    in
    case targetInDirection of
        Just ( _, aim ) ->
            ( [ lobFrom (muzzleOn (sideOf aim)) slot aim startId ], camBias, targetHeading )

        Nothing ->
            let
                vel =
                    broadsideVelocity state sideSign
            in
            -- Keep the current heading: turning the ship towards
            -- `targetHeading` after the ball has left would swing the hull
            -- away from the ball's line, so in flight it would no longer
            -- be at 90 degrees to the boat.
            ( [ { id = startId, sourceSlot = slot, position = muzzleOn sideSign, velocity = vel, age = 0 } ], camBias, state.heading )


{-| Velocity of an untargeted broadside ball fired on `sideSign` (1
starboard, -1 port): 90 degrees to the boat's heading (starboard is
(cos h, -sin h), as in `findBroadsideTarget`). The ball leaves the muzzle
square to the hull and keeps the ship's way on, so in the ship's frame it
still flies at 90 degrees and does not drift aft of a fast boat.
-}
broadsideVelocity : SailingState -> Float -> Vec3
broadsideVelocity state sideSign =
    let
        headingRad =
            degrees state.heading

        ( sideX, sideZ ) =
            if sideSign > 0 then
                ( cos headingRad, 0 - sin headingRad )

            else
                ( 0 - cos headingRad, sin headingRad )
    in
    Vec3.add (vec3 (sideX * 22.0) 5.5 (sideZ * 22.0)) (shipVelocity state)


{-| Velocity of a ball from a built cannon: the barrel `direction` (boat
space) turned by the heading into the world as `muzzleWorld` turns the
muzzle, levelled and scaled to the broadside's 22 m/s, with the broadside's
5.5 m/s upward lob and the ship's own velocity added (so a moving ship does
not leave its shot behind). A barrel standing (nearly) upright has no useful
bearing and fires square out on the cannon's side, as the broadside does.
-}
cannonVelocity : SailingState -> { a | side : Float, direction : Vec3 } -> Vec3
cannonVelocity state muzzle =
    let
        d =
            Vec3.toRecord muzzle.direction

        rad =
            degrees state.heading

        wx =
            d.x * cos rad + d.z * sin rad

        wz =
            d.z * cos rad - d.x * sin rad

        len =
            sqrt (wx * wx + wz * wz)
    in
    if len < 0.2 then
        broadsideVelocity state
            (if muzzle.side >= 0 then
                1.0

             else
                -1.0
            )

    else
        Vec3.add (vec3 (wx / len * cannonPower) (cannonPower * cannonElevation) (wz / len * cannonPower)) (shipVelocity state)


{-| A built cannon's full power: the horizontal speed (m/s) of its ball, as
`cannonVelocity` fires it.
-}
cannonPower : Float
cannonPower =
    22.0


{-| Rise over run of a built cannon's shot (5.5 m/s up at full power).
-}
cannonElevation : Float
cannonElevation =
    0.25


{-| The least horizontal speed a ranged cannon shot leaves with, so a target
right under the muzzle still gets a short lob rather than a dropped ball.
-}
cannonMinPower : Float
cannonMinPower =
    4.0


{-| Horizontal launch speed (m/s) for a built cannon's ball, at its fixed
elevation (`cannonElevation`), to come down `distance` m away and `drop` m
below the muzzle: the power that fits the target's distance, clamped to
`cannonMinPower` .. `cannonPower`. A target beyond the cannon's reach gets
full power (the ball falls short at the cannon's maximum range).
-}
cannonLaunchSpeed : Float -> Float -> Float
cannonLaunchSpeed distance drop =
    let
        denom =
            2 * (cannonElevation * distance + drop)
    in
    if denom <= 1.0e-6 then
        cannonPower

    else
        clamp cannonMinPower cannonPower (sqrt (gravity * distance * distance / denom))


{-| Velocity of a ball from a built cannon with a `target` (a foe's world
position) in mind. With the target within the cannon's arc (less than about
49 degrees off its barrel, as `fireTowardsFrom` judges "near the line of
fire") the ball is aimed at it from the muzzle with the power that fits its
distance (`cannonLaunchSpeed`): it lands on the target instead of flying
over it, and a target beyond the cannon's reach gets a full-power shot that
falls short, unless it is high over the muzzle (`raisedLobDrop`), which
gets a raised lob onto it. Like `lobFrom` such a ranged shot is aimed in the world, so the
ship's own velocity is not added. With no target, or one outside the arc,
the ball goes along the barrel at full power (`cannonVelocity`).
-}
cannonShotVelocity : SailingState -> { a | position : Vec3, side : Float, direction : Vec3 } -> Maybe Vec3 -> Vec3
cannonShotVelocity state muzzle target =
    let
        barrel =
            Vec3.toRecord (Vec3.sub (cannonVelocity state muzzle) (shipVelocity state))

        barrelLen =
            sqrt (barrel.x * barrel.x + barrel.z * barrel.z)

        o =
            Vec3.toRecord (muzzleWorld state muzzle)
    in
    case target of
        Just aim ->
            let
                a =
                    Vec3.toRecord aim

                dx =
                    a.x - o.x

                dz =
                    a.z - o.z

                d =
                    sqrt (dx * dx + dz * dz)

                inArc =
                    d > 1.5 && barrelLen > 1.0e-6 && (dx * barrel.x + dz * barrel.z) / (d * barrelLen) > 0.65

                -- As `lobFrom`: aim a little above the target's waterline.
                drop =
                    o.y - (a.y + 0.6)

                vh =
                    cannonLaunchSpeed d drop
            in
            if inArc then
                let
                    t =
                        d / vh

                    vy =
                        if vh >= cannonPower && drop > raisedLobDrop then
                            cannonPower * cannonElevation

                        else
                            -- In reach at the fixed elevation, or a target
                            -- high over the muzzle (a building up on an
                            -- island, `raisedLobDrop`): the lob that comes
                            -- down on it.
                            (0 - drop + 0.5 * gravity * t * t) / t
                in
                vec3 (dx / d * vh) vy (dz / d * vh)

            else
                cannonVelocity state muzzle

        Nothing ->
            cannonVelocity state muzzle


{-| A target more than this far (m) over a built cannon's muzzle (a
negative drop, see `cannonShotVelocity`) is above the fixed elevation's
arc, which rises only about 1.5 m: the barrel is raised to lob the ball
onto it at full horizontal power, as `lobFrom` lobs a broadside. No ship's
waterline is ever this high over a muzzle, even in a storm swell, so shots
at ships are as before; the buildings on the islands are (see
`Sails.Structures`).
-}
raisedLobDrop : Float
raisedLobDrop =
    -2.5


{-| Fire one ball from a chosen cannon (a tap on the drawn cannon, see
`Sails.CannonPick`) at the `target` it is fired at (see
`cannonShotVelocity`): the ball leaves that muzzle (in world space,
`muzzleWorld`) and, when the target is in that cannon's arc, flies at it with
the power that fits its distance. With Nothing it goes along the cannon's
own barrel (`Sails.ShipMesh.Muzzle`'s `direction`, see `cannonVelocity`), so
a bow chaser fires ahead, a stern chaser astern and a side gun out to its
side. Returns the same triple as `fireTowardsFrom`: the balls, the camera
bias and the heading, which is the current one: a cannon shot never turns the
ship (`Pages.Sail` sets no turn target for it).
-}
fireCannonAt : { a | position : Vec3, side : Float, direction : Vec3 } -> Maybe Vec3 -> Int -> SailingState -> Int -> ( List Cannonball, Float, Float )
fireCannonAt muzzle target slot state startId =
    let
        ball =
            { id = startId
            , sourceSlot = slot
            , position = muzzleWorld state muzzle
            , velocity = cannonShotVelocity state muzzle target
            , age = 0
            }
    in
    ( [ ball ]
    , shotBearing state ball
    , state.heading
    )


{-| The world bearing (degrees, as the heading: 0 along +Z, 90 along +X) a
ball flies on as seen from the ship: its horizontal velocity with the ship's
own velocity taken off (the camera rides with the ship).
-}
shotBearing : SailingState -> Cannonball -> Float
shotBearing state ball =
    let
        v =
            Vec3.toRecord (Vec3.sub ball.velocity (shipVelocity state))
    in
    atan2 v.x v.z * 180.0 / pi


{-| The ship's horizontal velocity (m/s): its speed along its heading, as
`stepSailing` moves it (the course current is not included).
-}
shipVelocity : SailingState -> Vec3
shipVelocity state =
    let
        rad =
            degrees state.heading
    in
    vec3 (sin rad * state.speed) 0 (cos rad * state.speed)


{-| Move cannonballs; the ones that reach the water become splashes. `sea`
is the sea state of the weather (see `seaElevation`), so a ball splashes on
the same swell the sea is drawn with.
-}
stepProjectiles : Float -> Float -> Float -> List Cannonball -> ( List Cannonball, List CombatImpact )
stepProjectiles sea dt time balls =
    let
        stepOne ball ( alive, splashes ) =
            let
                p =
                    Vec3.toRecord ball.position

                v =
                    Vec3.toRecord ball.velocity

                vy =
                    v.y - gravity * dt

                nx =
                    p.x + v.x * dt

                ny =
                    p.y + vy * dt

                nz =
                    p.z + v.z * dt

                water =
                    seaElevation sea nx nz time
            in
            if ball.age + dt > 4.0 then
                ( alive, splashes )

            else if ny <= water then
                ( alive, { id = ball.id, position = vec3 nx water nz, age = 0, isHit = False } :: splashes )

            else
                ( { ball | position = vec3 nx ny nz, velocity = vec3 v.x vy v.z, age = ball.age + dt } :: alive
                , splashes
                )
    in
    List.foldl stepOne ( [], [] ) balls


{-| Balls hitting the pirate ships (`Sails.Pirates`): never a crewmate's ship,
whose hull is in its own game. A ball hits a ship within that ship's `radius`
(m) of its position, so a big frigate is easier to hit than a small sloop
(see `Sails.Pirates.hitRadius`). Returns surviving balls, flashes and the
slots hit.
-}
checkShipHits : List Cannonball -> List { slot : Int, position : Vec3, radius : Float } -> ( List Cannonball, List CombatImpact, List Int )
checkShipHits balls ships =
    let
        step ball ( alive, flashes, slots ) =
            case List.filter (\s -> s.slot /= ball.sourceSlot && Vec3.distance ball.position s.position <= s.radius) ships |> List.head of
                Just ship ->
                    ( alive, { id = ball.id, position = ball.position, age = 0, isHit = True } :: flashes, ship.slot :: slots )

                Nothing ->
                    ( ball :: alive, flashes, slots )
    in
    List.foldl step ( [], [], [] ) balls


{-| Push the boat clear of ships (pirates) it has run into, the way it is
pushed off an island: it stops dead where it struck and bumps back, losing
most of its speed. Each ship has its own `radius` (m), the size of its
hull (see `Sails.Pirates.collisionRadius`).
-}
bumpShips : List { position : Vec3, radius : Float } -> SailingState -> SailingState
bumpShips ships state =
    List.foldl (\ship -> bumpShip ship.radius ship.position) state ships


bumpShip : Float -> Vec3 -> SailingState -> SailingState
bumpShip shipRadius ship state =
    let
        p =
            Vec3.toRecord state.position

        s =
            Vec3.toRecord ship

        dx =
            p.x - s.x

        dz =
            p.z - s.z

        d =
            sqrt (dx * dx + dz * dz)

        minD =
            boatRadius + shipRadius
    in
    if d < minD && d > 0.001 then
        { state
            | position = vec3 (s.x + dx / d * minD) p.y (s.z + dz / d * minD)
            , speed = state.speed * 0.6
            , bumped = True
        }

    else
        state


{-| A ball flown on by `seconds` of its own flight, as if it had been fired
that long ago: a crewmate's shot that took that long to reach this page. Only
the ballistic arc; `stepProjectiles` checks the water on the next frame, so a
ball already under the sea splashes then.
-}
flownOn : Float -> Cannonball -> Cannonball
flownOn seconds ball =
    let
        p =
            Vec3.toRecord ball.position

        v =
            Vec3.toRecord ball.velocity

        t =
            max 0 seconds
    in
    { ball
        | position = vec3 (p.x + v.x * t) (p.y + v.y * t - 0.5 * gravity * t * t) (p.z + v.z * t)
        , velocity = vec3 v.x (v.y - gravity * t) v.z
        , age = ball.age + t
    }


{-| Balls from the pirate ships that reach the boat at `boat` (its deck
height is a metre up): they hit it and are gone. Returns the balls still
flying, their hit flashes and how many hit.
-}
checkBoatHits : Vec3 -> List Cannonball -> ( List Cannonball, List CombatImpact, Int )
checkBoatHits boat balls =
    let
        deck =
            Vec3.add boat (vec3 0 1 0)

        step ball ( alive, flashes, hits ) =
            if Vec3.distance ball.position deck <= 2.6 then
                ( alive, { id = ball.id, position = ball.position, age = 0, isHit = True } :: flashes, hits + 1 )

            else
                ( ball :: alive, flashes, hits )
    in
    List.foldl step ( [], [], 0 ) balls


stepImpacts : Float -> List CombatImpact -> List CombatImpact
stepImpacts dt impacts =
    List.filterMap
        (\imp ->
            if imp.age + dt < 0.7 then
                Just { imp | age = imp.age + dt }

            else
                Nothing
        )
        impacts



-- REGALIA & CITADEL STANDARDS


{-| Initial standards: one for each faction, safe at their citadels.
-}
initStandards : List StandardState
initStandards =
    [ AtCitadel Pirates
    , AtCitadel BlueCoats
    , AtCitadel RedCoats
    ]


{-| Assigns a faction to a multiplayer slot or player seat.
-}
factionForSlot : Int -> Faction
factionForSlot slot =
    case modBy 3 slot of
        1 ->
            Pirates

        2 ->
            BlueCoats

        _ ->
            RedCoats


{-| Town corresponding to a faction's stronghold citadel.
-}
factionTown : Course -> Faction -> Maybe Town
factionTown course faction =
    course.towns
        |> List.filter (\t -> t.faction == Just faction)
        |> List.head


{-| Harbour water coordinate for a faction's citadel.
-}
factionHarbourPoint : Course -> Faction -> Vec3
factionHarbourPoint course faction =
    case factionTown course faction of
        Just town ->
            shorePoint town.island town.bearing ((town.island.radius + harbourOffshore) / town.island.radius)

        Nothing ->
            course.startPosition


{-| Advance standard states over time (bobbing age at sea, resetting to citadel after 60s).
-}
stepStandards : Float -> List StandardState -> List StandardState
stepStandards dt standards =
    List.map
        (\std ->
            case std of
                AtSea faction pos age ->
                    if age + dt > 60.0 then
                        AtCitadel faction

                    else
                        AtSea faction pos (age + dt)

                other ->
                    other
        )
        standards


{-| Whether a boat is close and slow enough to seize an enemy faction standard at its citadel.
-}
canSeizeStandard : Vec3 -> Float -> Course -> Faction -> StandardState -> Bool
canSeizeStandard boatPos boatSpeed course enemyFaction standard =
    case standard of
        AtCitadel f ->
            if f == enemyFaction && boatSpeed < 3.0 then
                horizontalDistance boatPos (factionHarbourPoint course enemyFaction) <= harbourRadius

            else
                False

        _ ->
            False


{-| Whether a boat is close enough (within 4.5 m) to recover a standard floating at sea.
-}
canRecoverStandardAtSea : Vec3 -> StandardState -> Bool
canRecoverStandardAtSea boatPos standard =
    case standard of
        AtSea _ pos _ ->
            horizontalDistance boatPos pos <= 4.5

        _ ->
            False


{-| Whether a boat carrying an enemy standard is close and slow enough at its home harbor to repatriate it.
-}
canRepatriateStandard : Vec3 -> Float -> Course -> Faction -> Maybe Faction -> Bool
canRepatriateStandard boatPos boatSpeed course homeFaction carried =
    case carried of
        Just enemyFaction ->
            if enemyFaction /= homeFaction && boatSpeed < 3.0 then
                horizontalDistance boatPos (factionHarbourPoint course homeFaction) <= harbourRadius

            else
                False

        Nothing ->
            False



-- CORAL REEFS & DRAFT DYNAMICS


{-| The coral reef shoals of a course: its `Reef` decoration.
-}
reefsOf : Course -> List Vec3
reefsOf course =
    List.filterMap
        (\d ->
            if d.kind == Reef then
                Just (vec3 d.x 0 d.z)

            else
                Nothing
        )
        course.decor


{-| Radius (m) of a coral reef shoal.
-}
coralReefRadius : Float
coralReefRadius =
    6.0


{-| Draft threshold (m) above which a vessel risks grounding on shallow coral reefs.
Light boats under 1.0 m clear the reef shallows safely.
-}
reefDraftLimit : Float
reefDraftLimit =
    1.0


{-| Nominal draft (m) for each boat type:

  - Catamaran: 0.6 m (light / shallow)
  - Cutter: 0.8 m (light / shallow)
  - Sloop: 1.1 m (deep)
  - Schooner: 1.3 m (deep)
  - CustomShip: 1.1 m (deep)

-}
boatDraft : Boat -> Float
boatDraft boat =
    case boat.kind of
        Catamaran ->
            0.6

        Cutter ->
            0.8

        Sloop ->
            1.1

        Schooner ->
            1.3

        CustomShip ->
            1.1


{-| Effective draft taking Keel Burden into account: carrying a Regalia standard
weighs down the keel, adding 0.5 m to draft so even shallow-draft boats risk grounding.
-}
effectiveDraft : Boat -> SailingState -> Float
effectiveDraft boat state =
    let
        base =
            boatDraft boat
    in
    case state.carriedStandard of
        Just _ ->
            base + 0.5

        Nothing ->
            base


{-| Whether a boat has deep draft (draft >= 1.0 m) that risks grounding on reefs.
-}
isDeepDraft : Boat -> SailingState -> Bool
isDeepDraft boat state =
    effectiveDraft boat state >= reefDraftLimit


{-| Check if a boat suffers a coral reef grounding scrape this step.
A deep-draft boat (or any boat under Keel Burden carrying a Regalia standard)
that enters within coralReefRadius (6.0 m) of a reef center suffers a shallow
rock grounding scrape, returning an impact speed (~8.8 m/s, yielding ~20% knock damage).
Scraping while remaining inside does not re-trigger every frame.
-}
checkReefGrounding : List Vec3 -> Boat -> SailingState -> SailingState -> Maybe Float
checkReefGrounding reefs boat before after =
    if not (isDeepDraft boat after) then
        Nothing

    else
        let
            inside reef pos =
                horizontalDistance pos reef <= coralReefRadius

            newlyGrounded reef =
                inside reef after.position
                    && not (inside reef before.position && isDeepDraft boat before)
        in
        case List.filter newlyGrounded reefs of
            _ :: _ ->
                Just (max 8.8 before.speed)

            [] ->
                Nothing
