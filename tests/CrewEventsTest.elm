module CrewEventsTest exposing (suite)

{-| What a room tells this page about the crewmates' cannon shots, landings
and boardings (`Sails.Crew`): shots fly on from where they left, a landed
party stands on its island until it boards or its ship is wrecked, and this
ship's own shots are not flown again.
-}

import Dict
import Expect
import Game.Multiplayer exposing (RemotePlayer, Role(..), RoomEvent, RoomState, RoomStatus(..))
import Json.Decode as Decode
import Json.Encode as Encode
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Sails.Crew as Crew
import Sails.Types exposing (Cannonball)
import Test exposing (Test, describe, test)


{-| A crewmate in `slot` who is in the room.
-}
crewmate : Int -> RemotePlayer
crewmate slot =
    { slot = slot
    , id = "p" ++ String.fromInt slot
    , name = "Crewmate"
    , vehicleId = ""
    , vehicleReady = False
    , vehicleLoaded = False
    , position = vec3 0 0 0
    , rotation = vec3 0 0 0
    , speed = 0
    , progress = 0
    , finished = False
    , finishTime = Nothing
    }


room : List RoomEvent -> RoomState
room events =
    roomWith [ crewmate 2 ] events


roomWith : List RemotePlayer -> List RoomEvent -> RoomState
roomWith players events =
    { roomId = "ABCD"
    , courseId = "course"
    , role = HostCommentator
    , mySlot = 1
    , status = InRace
    , countdown = 0
    , players = players
    , maxPlayers = 4
    , events = events
    }


{-| A room event from `slot` of `kind` at `position`, whose data is the
event's encoded value (the fields `Crew` reads are at its top level).
-}
received : Int -> String -> Vec3 -> Encode.Value -> RoomEvent
received slot kind position encoded =
    { slot = slot
    , id = kind ++ String.fromInt slot
    , kind = kind
    , at = Decode.decodeValue (Decode.field "at" Decode.float) encoded |> Result.withDefault 0
    , position = position
    , data = encoded
    }


ball : Cannonball
ball =
    { id = 7
    , sourceSlot = 1
    , position = vec3 1 2 3
    , velocity = vec3 4 5 6
    , age = 0.5
    }


suite : Test
suite =
    describe "crew room events"
        [ test "a crewmate's cannon shot flies on from where it left, with its velocity" <|
            \_ ->
                case Crew.heardShots 3.0 (room [ received 2 "cannonShot" (vec3 1 2 3) (Crew.cannonShotEvent 3.0 ball) ]) of
                    [ shot ] ->
                        Expect.all
                            [ \s -> s.sourceSlot |> Expect.equal 2
                            , \s -> Vec3.toRecord s.position |> Expect.equal { x = 1, y = 2, z = 3 }
                            , \s -> Vec3.toRecord s.velocity |> Expect.equal { x = 4, y = 5, z = 6 }
                            ]
                            shot

                    other ->
                        Expect.fail ("expected one shot, got " ++ String.fromInt (List.length other))
        , test "this ship's own shots are not flown again" <|
            \_ ->
                Crew.heardShots 3.0 (room [ received 1 "cannonShot" (vec3 1 2 3) (Crew.cannonShotEvent 3.0 ball) ])
                    |> Expect.equal []
        , test "a crewmate's landing stands the party on its island until it boards" <|
            \_ ->
                let
                    standing =
                        Crew.heardCrews (room [ received 2 "landed" (vec3 10 0 20) (Crew.landedEvent 4.0 3 (vec3 10 0 20) 90) ]) Dict.empty
                in
                Expect.all
                    [ \_ -> Dict.get 2 standing |> Maybe.map .island |> Expect.equal (Just 3)
                    , \_ -> Dict.get 2 standing |> Maybe.map .heading |> Expect.equal (Just 90)
                    , \_ ->
                        Crew.heardCrews (room [ received 2 "boarded" (vec3 10 0 20) (Crew.boardedEvent 5.0 (vec3 10 0 20)) ]) standing
                            |> Dict.isEmpty
                            |> Expect.equal True
                    ]
                    ()
        , test "a shot that took time to arrive is flown on by that time" <|
            \_ ->
                case Crew.heardShots 3.5 (room [ received 2 "cannonShot" (vec3 1 2 3) (Crew.cannonShotEvent 3.0 ball) ]) of
                    [ shot ] ->
                        Expect.all
                            [ \s -> Vec3.getX s.position |> Expect.within (Expect.Absolute 0.001) 2.6
                            , \s -> Vec3.getZ s.position |> Expect.within (Expect.Absolute 0.001) 5.4
                            , \s -> s.age |> Expect.within (Expect.Absolute 0.001) 0.4
                            ]
                            shot

                    other ->
                        Expect.fail ("expected one shot, got " ++ String.fromInt (List.length other))
        , test "a walking crewmate's party is moved to where it is now" <|
            \_ ->
                let
                    landed =
                        Crew.heardCrews (room [ received 2 "landed" (vec3 10 0 20) (Crew.landedEvent 4.0 3 (vec3 10 0 20) 90) ]) Dict.empty

                    walked =
                        Crew.heardCrews (room [ received 2 "crewAt" (vec3 12 0 22) (Crew.crewAtEvent 5.0 3 (vec3 12 0 22) 45) ]) landed
                in
                Dict.get 2 walked
                    |> Maybe.map (\shore -> ( Vec3.toRecord shore.position, shore.heading, shore.island ))
                    |> Expect.equal (Just ( { x = 12, y = 0, z = 22 }, 45, 3 ))
        , test "a crewmate who left the room takes their party with them" <|
            \_ ->
                let
                    standing =
                        Crew.heardCrews (room [ received 2 "landed" (vec3 10 0 20) (Crew.landedEvent 4.0 3 (vec3 10 0 20) 90) ]) Dict.empty
                in
                Crew.heardCrews (roomWith [] []) standing
                    |> Dict.isEmpty
                    |> Expect.equal True
        , test "a wrecked crewmate's party is gone too" <|
            \_ ->
                let
                    standing =
                        Crew.heardCrews (room [ received 2 "landed" (vec3 10 0 20) (Crew.landedEvent 4.0 3 (vec3 10 0 20) 90) ]) Dict.empty
                in
                Crew.heardCrews (room [ received 2 "wrecked" (vec3 0 0 0) (Crew.wreckedEvent 5.0 (vec3 0 0 0) 0) ]) standing
                    |> Dict.isEmpty
                    |> Expect.equal True
        ]
