module Sails.Crew exposing
    ( boardedEvent
    , cannonShotEvent
    , crewAtEvent
    , heardCrews
    , heardShots
    , heardWrecks
    , landedEvent
    , wreckedEvent
    )

{-| The cooperative rules of an online room: everyone in a room sails the
same archipelago together, sharing cannon shots, wrecks and land parties.
-}

import Dict exposing (Dict)
import Game.Multiplayer as Multiplayer exposing (RoomState)
import Json.Decode as Decode
import Json.Encode as Encode
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Sails.LandParty as LandParty
import Sails.Physics as Physics
import Sails.Types exposing (Cannonball)


wreckedKind : String
wreckedKind =
    "wrecked"


{-| The room event that tells the crew this ship was wrecked at crew clock
`at`, where it was and the compass `heading` it was sailing, so the others
see it break up into its own bricks (`Sails.Wreck`).
-}
wreckedEvent : Float -> Vec3 -> Float -> Encode.Value
wreckedEvent at position heading =
    Multiplayer.encodeEvent { kind = wreckedKind, at = at, position = position, fields = [ ( "heading", Encode.float heading ) ] }


{-| The crewmates' wrecks a room state tells of: whose ship (`slot`), where
and on what heading.
-}
heardWrecks : RoomState -> List { slot : Int, position : Vec3, heading : Float }
heardWrecks room =
    room.events
        |> List.filter (\e -> e.kind == wreckedKind && e.slot /= room.mySlot)
        |> List.map
            (\e ->
                { slot = e.slot
                , position = e.position
                , heading = Decode.decodeValue (Decode.field "heading" Decode.float) e.data |> Result.withDefault 0
                }
            )


cannonShotKind : String
cannonShotKind =
    "cannonShot"


{-| The room event that tells the crew this ship fired `ball` at crew clock
`at`: where the ball left and its velocity, so the crewmates' games fly it on
and it can hit their own ships (see `heardShots`).
-}
cannonShotEvent : Float -> Cannonball -> Encode.Value
cannonShotEvent at ball =
    let
        v =
            Vec3.toRecord ball.velocity
    in
    Multiplayer.encodeEvent
        { kind = cannonShotKind
        , at = at
        , position = ball.position
        , fields = [ ( "vx", Encode.float v.x ), ( "vy", Encode.float v.y ), ( "vz", Encode.float v.z ) ]
        }


{-| The crewmates' cannon shots a room state tells of, as balls flying from
where they left (`id` 0: the page numbers them).
-}
heardShots : Float -> RoomState -> List Cannonball
heardShots clock room =
    room.events
        |> List.filter (\e -> e.kind == cannonShotKind && e.slot /= room.mySlot)
        |> List.map
            (\e ->
                let
                    field name =
                        Decode.decodeValue (Decode.field name Decode.float) e.data |> Result.withDefault 0

                    -- The shot left at the sender's crew clock `e.at`; the
                    -- crew clocks run from the same room start, so the gap
                    -- is the time it spent on its way (capped: an older one
                    -- is not worth flying on).
                    transit =
                        min maxTransit (max 0 (clock - e.at))
                in
                Physics.flownOn transit
                    { id = 0
                    , sourceSlot = e.slot
                    , position = e.position
                    , velocity = vec3 (field "vx") (field "vy") (field "vz")
                    , age = 0
                    }
            )


{-| The longest flight (seconds) a shot is flown on by when it arrives. Crew
clocks drift apart (a hidden or slow page loses frames), so a larger gap says
more about the drift than the flight: a shot is flown on at most this far, so
a drifted one is not pushed under the sea.
-}
maxTransit : Float
maxTransit =
    0.4


landedKind : String
landedKind =
    "landed"


boardedKind : String
boardedKind =
    "boarded"


{-| The room event that tells the crew this ship's land party went ashore on
`island` (its index in the course), at the `landingSpot` it came up on, facing
`heading`.
-}
landedEvent : Float -> Int -> Vec3 -> Float -> Encode.Value
landedEvent at island landingSpot heading =
    partyEvent landedKind at island landingSpot heading


{-| Where the land party ashore is now, sent again as it walks (about twice a
second, see `crewAtEvent`'s caller), so the crewmates see it walk.
-}
crewAtEvent : Float -> Int -> Vec3 -> Float -> Encode.Value
crewAtEvent at island position heading =
    partyEvent crewAtKind at island position heading


partyEvent : String -> Float -> Int -> Vec3 -> Float -> Encode.Value
partyEvent kind at island position heading =
    Multiplayer.encodeEvent
        { kind = kind
        , at = at
        , position = position
        , fields = [ ( "island", Encode.int island ), ( "heading", Encode.float heading ) ]
        }


crewAtKind : String
crewAtKind =
    "crewAt"


{-| The room event that tells the crew this ship's land party is back aboard
(or was taken off the island).
-}
boardedEvent : Float -> Vec3 -> Encode.Value
boardedEvent at position =
    Multiplayer.encodeEvent { kind = boardedKind, at = at, position = position, fields = [] }


{-| The crewmates' land parties as this page shows them: a party that landed
is standing on its island (`LandParty.Shore`); one that boarded, a ship
wrecked, or a crewmate who left the room is gone. Keyed by the ship's slot.
-}
heardCrews : RoomState -> Dict Int LandParty.Shore -> Dict Int LandParty.Shore
heardCrews room crews =
    room.events
        |> List.filter (\e -> e.slot /= room.mySlot)
        |> List.foldl
            (\e acc ->
                if e.kind == landedKind || e.kind == crewAtKind then
                    let
                        field name decoder =
                            Decode.decodeValue (Decode.field name decoder) e.data
                    in
                    case ( field "island" Decode.int, field "heading" Decode.float ) of
                        ( Ok island, Ok heading ) ->
                            Dict.insert e.slot
                                { island = island
                                , stage = LandParty.OnFoot
                                , position = e.position
                                , heading = heading
                                , speed = 0
                                , landingSpot = e.position
                                , sinceLanded = 0
                                , landFrom = e.position
                                , returnTo = e.position
                                }
                                acc

                        _ ->
                            acc

                else if e.kind == boardedKind || e.kind == wreckedKind then
                    Dict.remove e.slot acc

                else
                    acc
            )
            (Dict.filter (\slot _ -> List.any (\p -> p.slot == slot) room.players) crews)
