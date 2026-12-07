module Sails.CameraRig exposing
    ( Follow
    , cannonShotBias
    , chaseDistance
    , dampAngle
    , followView
    , initFollow
    , jolt
    , knockShake
    , setCannonShotFocus
    , setFourthFraming
    , setShootFocus
    , stepFollow
    , stepFollowWithHint
    , stepSharedFollow
    )

{-| Camera placement for Brick Sails.

The game camera is a close chase camera, framed like Brick Racer's chase
camera: it sits about one and a half boat lengths behind the boat, looking
down at about 24 degrees (0.42 rad, inside the racer's
0.16 to 0.45 rad chase range), a little round to one side (a three-quarter
view) so the tall brick masts are seen from the side rather than end-on. It
aims at the boat at mid-mast height, half a metre ahead as the racer aims
just ahead of the car, follows the boat quickly, turns towards
the next buoy and pulls back only a few metres when the buoy is far. It stays centred on
the boat (it no longer slides towards the buoy), so the close camera keeps
the hull on screen.
As in Brick Racer, its aim leads a little towards the way the bow is turning
(`turnLeadMax`), speed sinks the view a degree or two (`speedSinkMax`), and a
hard knock on rock or a break-up jolts it with a short shake scaled to the
hit (`knockShake`, `jolt`); light nudges do not. The distance is unchanged,
so the whole boat stays on a landscape phone screen.
It is close enough for the player's own build to fill most of a phone
screen. At this range the tip of the tallest brick masthead (9 m, see
`Sails.ShipMesh`) and the stern corner nearest the camera reach the edges of
the 45 degree view.

-}

import Math.Vector3 as Vec3 exposing (Vec3, vec3)


{-| Smoothed follow-camera state: the compass yaw the camera looks along,
its distance from the focus point and the focus point itself; the boat's
heading last frame (for its turn rate), the sideways turn lead in metres,
how many degrees speed sinks the view, and the shake (0 to 1) with the clock
that drives its jitter.
-}
type alias Follow =
    { yaw : Float
    , distance : Float
    , focus : Vec3
    , heading : Float
    , lead : Float
    , sink : Float
    , shake : Float
    , clock : Float
    , broadsideBias : Float
    , shootFocusTimer : Float
    , shootBearing : Float
    , shotAlong : Bool
    , side : Float
    , fourthFraming : Bool
    , fourthSide : Float
    , fourthOffset : Float
    , aspect : Float
    }


pitchDegrees : Float
pitchDegrees =
    24.0


{-| The eye sits this many degrees round from straight behind the boat, a
three-quarter view: brick sails stand in the boat's centre line, so from
dead astern they would be seen edge-on.
-}
sideDegrees : Float
sideDegrees =
    18.0


{-| Height above the water the camera aims at: mid-mast (half of the 9 m
brick masthead), so the boat sits in the middle of the view as the racer's
car does.
-}
lookHeight : Float
lookHeight =
    4.0


initFollow : Vec3 -> Float -> Follow
initFollow boat heading =
    { yaw = heading
    , distance = chaseDistance
    , focus = boat
    , heading = heading
    , lead = 0
    , sink = 0
    , shake = 0
    , clock = 0
    , broadsideBias = 0
    , shootFocusTimer = 0
    , shootBearing = 0
    , shotAlong = False
    , side = 1
    , fourthFraming = False
    , fourthSide = 1
    , fourthOffset = 0
    , aspect = 16.0 / 9.0
    }


{-| Enable or disable rule-of-fourths horizontal framing (`first`/`last` fourth
based on current cannon/navigation/turn situation).
-}
setFourthFraming : Bool -> Follow -> Follow
setFourthFraming enabled follow =
    if enabled then
        { follow
            | fourthFraming = True
            , fourthOffset =
                if abs follow.fourthOffset < 0.01 then
                    follow.fourthSide

                else
                    follow.fourthOffset
        }

    else
        { follow
            | fourthFraming = False
            , fourthOffset = 0
        }


{-| Resting follow distance in metres, about one and a half boat lengths (a
brick boat is scaled to about 8.4 m long): close, so the player sees their
own build well.
-}
chaseDistance : Float
chaseDistance =
    13.0


{-| The most the camera pulls back past `chaseDistance` for a far buoy.
-}
maxPullBack : Float
maxPullBack =
    3.0


{-| How far ahead of the boat the camera aims, in metres: the racer aims
0.85 m (about one car radius) ahead of the car.
-}
lookAhead : Float
lookAhead =
    0.5


{-| Most the aim leads sideways towards a turn, in metres, and metres of
lead per radian a second of turn: a hard turn (about 30 degrees a second)
moves the aim a metre and a half, an eighth of the chase distance, as the
racer's 0.5 m is at its 3 to 4 m.
-}
turnLeadMax : Float
turnLeadMax =
    1.5


turnLeadGain : Float
turnLeadGain =
    3.0


{-| Most degrees speed sinks the view, at `sinkSpeed` m/s and above, for a
lower, faster feel without the boat getting smaller.
-}
speedSinkMax : Float
speedSinkMax =
    2.0


sinkSpeed : Float
sinkSpeed =
    10.0


{-| How far a full shake moves the aim, in metres, and how fast it dies
away (per second, as the racer's).
-}
shakeAmplitude : Float
shakeAmplitude =
    0.5


shakeDecay : Float
shakeDecay =
    5.0


{-| Shake (0 to 1) from a knock on rock at a closing speed in m/s: none for
a nudge that does no harm (under 2.5 m/s, see `Sails.Hull.knockDamage`),
then rising to about 0.8 for a full-speed crash (9 m/s).
-}
knockShake : Float -> Float
knockShake speed =
    clamp 0 1 (max 0 (speed - 2.5) * 0.12)


{-| Smoothly pivot camera towards cannon shot direction and hold focus while shooting is active.
`bearing` is the shot's world bearing in degrees (same convention as heading);
each frame the bias is recomputed as `bearing - yaw`, so the camera keeps
framing the shot while the ship turns. When the timer expires, the camera
starts returning to its usual position.
-}
setShootFocus : Float -> Float -> Follow -> Follow
setShootFocus bearing duration follow =
    { follow
        | shootBearing = bearing
        , shootFocusTimer = max 0 duration
        , shotAlong = False
    }


{-| `setShootFocus` for a shot from one built cannon (`Sails.Physics.fireCannonAt`),
which may fire ahead or astern as well as to a side: while the timer runs the
bias follows `cannonShotBias` instead of the broadside's 40 to 65 degrees, so
the view turns to look along the shot's bearing and then swings back to the
heading as after a broadside.
-}
setCannonShotFocus : Float -> Float -> Follow -> Follow
setCannonShotFocus bearing duration follow =
    { follow
        | shootBearing = bearing
        , shootFocusTimer = max 0 duration
        , shotAlong = True
    }


{-| Camera bias (degrees) for a cannon shot at `rel` degrees from the camera
yaw (-180 to 180, positive to starboard). It is continuous and keeps the
sign of `rel`: up to 40 degrees off the bow the view looks straight along
the shot (bias = rel, so a bow shot leaves the view looking ahead); from 40
to 90 it eases from 40 to 65, so a shot square to the hull is framed as a
broadside is (65); from 90 to 180 it turns on to look along the shot
(180 for a shot dead astern).
-}
cannonShotBias : Float -> Float
cannonShotBias rel =
    let
        a =
            min 180 (abs rel)

        mag =
            if a <= 40 then
                a

            else if a <= 90 then
                40 + (a - 40) * 0.5

            else
                65 + (a - 90) * (115 / 90)
    in
    if rel >= 0 then
        mag

    else
        0 - mag


{-| Add a shake (0 to 1) to the camera; shakes add up to at most 1.
-}
jolt : Float -> Follow -> Follow
jolt amount follow =
    { follow | shake = clamp 0 1 (follow.shake + max 0 amount) }


{-| Move an angle (degrees) towards a goal along the short way round.
-}
dampAngle : Float -> Float -> Float -> Float -> Float
dampAngle rate current goal dt =
    let
        d =
            goal - current - 360.0 * toFloat (floor ((goal - current + 180.0) / 360.0))
    in
    current + d * min 1 (rate * dt)


{-| Advance the follow camera one frame. `aspect` is width / height: a
narrow portrait screen pulls the camera back a little further. `speed` is
the boat's speed in m/s.
-}
stepFollow : Float -> Float -> Vec3 -> Float -> Float -> Maybe Vec3 -> Follow -> Follow
stepFollow dt aspect boat heading speed next follow =
    stepFollowWithHint dt aspect boat heading speed next next follow


{-| Advance the follow camera one frame with an optional world-space point of
interest `framingHint` used by rule-of-fourths framing to place the subject in
the first or last fourth of the viewport.
-}
stepFollowWithHint : Float -> Float -> Vec3 -> Float -> Float -> Maybe Vec3 -> Maybe Vec3 -> Follow -> Follow
stepFollowWithHint dt aspect boat heading speed next framingHint follow =
    let
        b =
            Vec3.toRecord boat

        ( goalYaw, goalFocus, separation ) =
            case next of
                Just n ->
                    let
                        nr =
                            Vec3.toRecord n

                        dx =
                            nr.x - b.x

                        dz =
                            nr.z - b.z

                        sep =
                            sqrt (dx * dx + dz * dz)

                        bearing =
                            atan2 dx dz * 180 / pi

                        lean =
                            bearing - heading - 360.0 * toFloat (floor ((bearing - heading + 180.0) / 360.0))

                        maxLean =
                            if aspect < 1 then
                                30

                            else
                                45
                    in
                    ( heading + clamp -maxLean maxLean (lean * 0.5)
                    , vec3 b.x 0 b.z
                    , sep
                    )

                Nothing ->
                    ( heading, vec3 b.x 0 b.z, 0 )

        -- A narrow portrait screen pulls back so a boat seen from the side
        -- still fits across it.
        portraitBoost =
            if aspect < 1 then
                1.25

            else
                1.0

        goalDistance =
            clamp chaseDistance (chaseDistance + maxPullBack) (chaseDistance + separation * 0.02) * portraitBoost

        -- Turn rate in radians a second, positive while the bow swings to
        -- starboard (the compass heading grows).
        turnRate =
            if dt > 0 then
                degrees (heading - follow.heading - 360.0 * toFloat (floor ((heading - follow.heading + 180.0) / 360.0))) / dt

            else
                0

        goalLead =
            clamp -turnLeadMax turnLeadMax (turnRate * turnLeadGain)

        goalSink =
            speedSinkMax * clamp 0 1 (abs speed / sinkSpeed)

        newYaw =
            dampAngle 3.5 follow.yaw goalYaw dt

        -- While the shot focus runs, aim the camera at the shot's world
        -- bearing, whatever the ship is doing.
        shotRel =
            follow.shootBearing - newYaw - 360.0 * toFloat (floor ((follow.shootBearing - newYaw + 180.0) / 360.0))

        -- A shot nearly dead astern keeps turning the way the bias already
        -- leans, so it does not flip between +180 and -180 (which would
        -- swing the view round through the bow).
        shotRelKept =
            if abs shotRel > 150 && shotRel * follow.broadsideBias < 0 && abs follow.broadsideBias > 1 then
                shotRel
                    + (if follow.broadsideBias > 0 then
                        360

                       else
                        -360
                      )

            else
                shotRel

        shotBias =
            if follow.shotAlong then
                cannonShotBias shotRelKept

            else
                (if shotRel >= 0 then
                    1.0

                 else
                    -1.0
                )
                    * clamp 40.0 65.0 (abs shotRel)

        nextBroadsideBias =
            if follow.shootFocusTimer > 0 then
                follow.broadsideBias + (shotBias - follow.broadsideBias) * min 1 (6.0 * dt)

            else if abs follow.broadsideBias < 0.1 then
                0

            else
                follow.broadsideBias * max 0 (1 - 2.5 * dt)

        nextSide =
            follow.side
                + ((if nextBroadsideBias < 0 then
                        -1

                    else
                        1
                   )
                    - follow.side
                  )
                * min 1 (3.0 * dt)

        nextEyeRad =
            degrees (newYaw + nextBroadsideBias + nextSide * sideDegrees)

        rightVec =
            vec3 -(cos nextEyeRad) 0 (sin nextEyeRad)

        turnFourthSide =
            if turnRate > 0.25 then
                -1.0

            else if turnRate < -0.25 then
                1.0

            else
                follow.fourthSide

        hintFourthSide =
            case framingHint of
                Just hintPos ->
                    let
                        hr =
                            Vec3.toRecord hintPos

                        hx =
                            hr.x - b.x

                        hz =
                            hr.z - b.z

                        hLen =
                            sqrt (hx * hx + hz * hz)
                    in
                    if hLen > 2.0 then
                        let
                            relX =
                                (hx * -(cos nextEyeRad) + hz * sin nextEyeRad) / hLen
                        in
                        if relX > 0.15 then
                            1.0

                        else if relX < -0.15 then
                            -1.0

                        else
                            turnFourthSide

                    else
                        turnFourthSide

                Nothing ->
                    turnFourthSide

        nextFourthSide =
            if follow.shootFocusTimer > 0 then
                let
                    sr =
                        degrees follow.shootBearing

                    shotDir =
                        vec3 (sin sr) 0 (cos sr)

                    dotRight =
                        Vec3.dot shotDir rightVec
                in
                if dotRight > 0.1 then
                    1.0

                else if dotRight < -0.1 then
                    -1.0

                else
                    follow.fourthSide

            else
                hintFourthSide

        targetFourth =
            if follow.fourthFraming then
                nextFourthSide

            else
                0.0

        nextFourthOffset =
            follow.fourthOffset + (targetFourth - follow.fourthOffset) * min 1 (2.8 * dt)
    in
    -- Rates as the racer's chase camera (distance 5, target 8.5 per second);
    -- yaw is slower than the racer's 9 so a tack or a buoy rounding swings
    -- the view round smoothly instead of snapping.
    { yaw = newYaw
    , distance = follow.distance + (goalDistance - follow.distance) * min 1 (5.0 * dt)
    , focus = Vec3.add follow.focus (Vec3.scale (min 1 (8.5 * dt)) (Vec3.sub goalFocus follow.focus))
    , heading = heading
    , lead = follow.lead + (goalLead - follow.lead) * min 1 (3.0 * dt)
    , sink = follow.sink + (goalSink - follow.sink) * min 1 (2.0 * dt)
    , shake =
        if follow.shake < 0.01 then
            0

        else
            follow.shake * max 0 (1 - shakeDecay * dt)
    , clock = follow.clock + dt
    , broadsideBias = nextBroadsideBias
    , shootFocusTimer =
        max 0 (follow.shootFocusTimer - dt)
    , shootBearing = follow.shootBearing
    , shotAlong = follow.shotAlong
    , side = nextSide
    , fourthFraming = follow.fourthFraming
    , fourthSide = nextFourthSide
    , fourthOffset = nextFourthOffset
    , aspect = max 0.3 aspect
    }


{-| Step a shared camera framing two hot-seat players simultaneously around
their midpoint, pulling back smoothly with separation so both stay visible.
-}
stepSharedFollow : Float -> Float -> Vec3 -> Float -> Vec3 -> Float -> Follow -> Follow
stepSharedFollow dt aspect pos1 heading1 pos2 heading2 follow =
    let
        r1 =
            Vec3.toRecord pos1

        r2 =
            Vec3.toRecord pos2

        mid =
            vec3 ((r1.x + r2.x) * 0.5) 0 ((r1.z + r2.z) * 0.5)

        dx =
            r2.x - r1.x

        dz =
            r2.z - r1.z

        sep =
            sqrt (dx * dx + dz * dz)

        safeAspect =
            max 0.3 aspect

        portraitBoost =
            if safeAspect < 1 then
                1.25

            else
                1.0

        sepGain =
            if safeAspect < 1 then
                1.05

            else
                0.72

        goalDistance =
            clamp (chaseDistance + 2.0) 58.0 ((chaseDistance + sep * sepGain) * portraitBoost)

        sx =
            sin (degrees heading1) + sin (degrees heading2)

        sz =
            cos (degrees heading1) + cos (degrees heading2)

        vecLen =
            sqrt (sx * sx + sz * sz)

        goalYaw =
            if vecLen < 0.15 then
                follow.yaw

            else
                atan2 sx sz * 180.0 / pi

        newYaw =
            dampAngle 3.0 follow.yaw goalYaw dt
    in
    { yaw = newYaw
    , distance = follow.distance + (goalDistance - follow.distance) * min 1 (5.0 * dt)
    , focus = Vec3.add follow.focus (Vec3.scale (min 1 (8.5 * dt)) (Vec3.sub mid follow.focus))
    , heading = newYaw
    , lead = follow.lead + (0 - follow.lead) * min 1 (3.0 * dt)
    , sink = follow.sink + (0 - follow.sink) * min 1 (2.0 * dt)
    , shake =
        if follow.shake < 0.01 then
            0

        else
            follow.shake * max 0 (1 - shakeDecay * dt)
    , clock = follow.clock + dt
    , broadsideBias = follow.broadsideBias * max 0 (1 - min 1 (4.0 * dt))
    , shootFocusTimer = 0
    , shootBearing = follow.shootBearing
    , shotAlong = False
    , side = 1
    , fourthFraming = False
    , fourthSide = 1
    , fourthOffset = 0
    , aspect = safeAspect
    }


{-| The yaw the camera looks along, in degrees. The side offset follows the
side of the shot: it mirrors when the broadside bias is negative, so a right
shot is framed as a mirror of a left shot. With no bias (sign of 0) it keeps
the old +sideDegrees behaviour.
-}
lookYawDegrees : Follow -> Float
lookYawDegrees follow =
    follow.yaw + follow.broadsideBias + follow.side * sideDegrees


{-| Eye and look-at point for the current follow state.
-}
followView : Follow -> { eye : Vec3, target : Vec3 }
followView follow =
    let
        effectiveYaw =
            follow.yaw + follow.broadsideBias

        yawRad =
            degrees effectiveYaw

        eyeRad =
            degrees (lookYawDegrees follow)

        pitch =
            degrees (pitchDegrees - follow.sink)

        back =
            follow.distance * cos pitch

        up =
            follow.distance * sin pitch

        f =
            Vec3.toRecord follow.focus

        -- Look a little ahead of the focus, at mid-mast height, and a
        -- little towards the way the bow is turning (starboard is
        -- (cos yaw, -sin yaw)).
        ahead =
            lookAhead

        lead =
            follow.lead

        t =
            follow.clock

        amp =
            follow.shake * shakeAmplitude

        jitter =
            if amp < 0.005 then
                vec3 0 0 0

            else
                vec3 (amp * sin (t * 53.0)) (amp * 0.6 * sin (t * 71.0)) (amp * cos (t * 61.0))

        target =
            vec3 (f.x + sin yawRad * ahead + cos yawRad * lead) lookHeight (f.z + cos yawRad * ahead - sin yawRad * lead)

        baseEye =
            vec3 (f.x - sin eyeRad * back) (lookHeight + up) (f.z - cos eyeRad * back)

        baseTarget =
            Vec3.add target jitter
    in
    if abs follow.fourthOffset > 0.0001 then
        let
            viewFwd =
                Vec3.normalize (Vec3.sub baseTarget baseEye)

            screenRight =
                Vec3.normalize (Vec3.cross viewFwd (vec3 0 1 0))

            focusDepth =
                max 1.0 (Vec3.dot (Vec3.sub follow.focus baseEye) viewFwd)

            halfWidth =
                focusDepth * tan (degrees 22.5) * follow.aspect

            shift =
                follow.fourthOffset * 0.5 * halfWidth

            lateral =
                Vec3.scale shift screenRight
        in
        { eye = Vec3.add baseEye lateral
        , target = Vec3.add baseTarget lateral
        }

    else
        { eye = baseEye
        , target = baseTarget
        }
