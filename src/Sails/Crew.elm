module Sails.Crew exposing
    ( Crew
    , allInPort
    , boardedEvent
    , cannonShotEvent
    , crewAtEvent
    , heardCrews
    , heardMoorings
    , heardShots
    , heardWrecks
    , landedEvent
    , mooredEvent
    , ofRoom
    , sharedTime
    , wreckedEvent
    )

{-| The cooperative rules of an online room: everyone in a room is one crew
sailing the same course together. Nobody wins or places; the voyage is done
when every ship of the crew is in port, and the crew shares one time.

Only the room voyage counts, from the host's start (`InRace`) on: a ship that
sails the course while the room waits in its lobby is warming up.

The crew's time is the crew clock (seconds since the room's start) when the
last ship moored. Each ship tells the room the clock it moored at, as a
`"moored"` room event, so every screen shows the same time even when one
page's clock fell behind (a hidden tab gets no frames).

-}

import Dict exposing (Dict)
import Game.Multiplayer as Multiplayer exposing (RoomState, RoomStatus(..))
import Json.Decode as Decode
import Json.Encode as Encode
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Sails.LandParty as LandParty
import Sails.Physics as Physics
import Sails.Types exposing (Cannonball)


{-| How many ships of the crew are in port, of how many.
-}
type alias Crew =
    { inPort : Int
    , total : Int
    }


{-| The crew of a room, given whether this player's own ship is in port
(fresher than the telemetry the room echoes back). Nothing alone, or while
the room is not on its voyage.
-}
ofRoom : Maybe RoomState -> Bool -> Maybe Crew
ofRoom maybeRoom ownInPort =
    case maybeRoom of
        Just room ->
            if onVoyage room then
                let
                    others =
                        crewmates room

                    count b =
                        if b then
                            1

                        else
                            0
                in
                Just
                    { inPort = count ownInPort + List.length (List.filter .finished others)
                    , total = 1 + List.length others
                    }

            else
                Nothing

        Nothing ->
            Nothing


onVoyage : RoomState -> Bool
onVoyage room =
    room.status == InRace || room.status == Finished


crewmates : RoomState -> List Multiplayer.RemotePlayer
crewmates room =
    List.filter (\p -> p.slot /= room.mySlot) room.players


{-| The whole crew is in port: the room's voyage is complete.
-}
allInPort : Crew -> Bool
allInPort crew =
    crew.total > 0 && crew.inPort >= crew.total


mooredKind : String
mooredKind =
    "moored"


{-| The room event that tells the crew this ship moored at crew clock `at`.
-}
mooredEvent : Float -> Vec3 -> Encode.Value
mooredEvent at position =
    Multiplayer.encodeEvent { kind = mooredKind, at = at, position = position, fields = [] }


{-| Add the crewmates' moorings a room state tells of (crew clock by slot).
-}
heardMoorings : RoomState -> Dict Int Float -> Dict Int Float
heardMoorings room moorings =
    room.events
        |> List.filter (\e -> e.kind == mooredKind && e.slot /= room.mySlot)
        |> List.foldl (\e acc -> Dict.insert e.slot e.at acc) moorings


{-| The crew's shared time: the latest mooring of the crew's ships. A ship
whose mooring this page has not heard of counts at this page's own clock.
-}
sharedTime : RoomState -> Dict Int Float -> Float -> Float
sharedTime room moorings clock =
    (room.mySlot :: List.map .slot (crewmates room))
        |> List.map (\slot -> Dict.get slot moorings |> Maybe.withDefault clock)
        |> List.maximum
        |> Maybe.withDefault clock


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
