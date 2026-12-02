module CoopTest exposing (suite)

{-| Cooperative play in an online room: the players sail the same archipelago
together, sharing cannon shots, wrecks and land parties.
-}

import Expect
import Game.Multiplayer as Multiplayer exposing (RemotePlayer, Role(..), RoomState, RoomStatus(..))
import I18n exposing (Language(..))
import Json.Encode as Encode
import Math.Vector3 exposing (vec3)
import Pages.Sail as Sail exposing (SailModel, SailMsg(..))
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.Crew as Crew
import Sails.Pirates as Pirates
import Sails.Wreck as Wreck
import Test exposing (Test, describe, test)


player : Int -> Bool -> RemotePlayer
player slot finished =
    { slot = slot
    , id = "p" ++ String.fromInt slot
    , name = "P" ++ String.fromInt slot
    , vehicleId = ""
    , vehicleReady = True
    , vehicleLoaded = True
    , position = vec3 0 0 (toFloat slot * 1000)
    , rotation = vec3 0 0 0
    , speed = 0
    , progress = 0
    , finished = finished
    , finishTime = Nothing
    }


{-| A room of `players`, seen by the player in slot `mySlot`.
-}
room : Role -> Int -> RoomStatus -> List RemotePlayer -> RoomState
room role mySlot status players =
    { roomId = "CREW42"
    , courseId = "island-loop"
    , role = role
    , mySlot = mySlot
    , status = status
    , countdown = 0
    , players = players
    , maxPlayers = 4
    , events = []
    }


sail : Maybe RoomState -> SailModel
sail maybeRoom =
    Sail.initSail En Boats.default Archipelago.defaultCourse True maybeRoom { available = False, enabled = False } 800 600


{-| One 20 ms frame.
-}
frame : SailModel -> SailModel
frame model =
    Tuple.first (Sail.update (Tick 20) model)


frames : Int -> SailModel -> SailModel
frames n model =
    List.foldl (\_ m -> frame m) model (List.range 1 n)


suite : Test
suite =
    describe "Cooperative rooms"
        [ describe "The crew's shared voyage"
            [ test "the crew clock runs while in a room" <|
                \_ ->
                    (frames 50 (sail (Just (room JoinedPlayer 2 InRace [ player 1 False, player 2 False ])))).crewClock
                        |> Expect.within (Expect.Absolute 0.001) 1.0
            , test "a crewmate's wrecked ship breaks up here into its own build's parts" <|
                \_ ->
                    let
                        mate =
                            player 1 False

                        r =
                            room JoinedPlayer 2 InRace [ { mate | vehicleId = "vehicle:abc" }, player 2 False ]

                        wrecked =
                            { id = "w1", slot = 1, kind = "wrecked", at = 3, position = vec3 5 0 7, data = Encode.object [ ( "heading", Encode.float 90 ) ] }

                        heard =
                            Tuple.first (Sail.update (UpdateMultiplayerRoom { r | events = [ wrecked ] }) (sail (Just r)))
                    in
                    Expect.all
                        [ \_ -> Expect.equal [ ( 1, 90 ) ] (List.map (\w -> ( w.slot, w.heading )) (Crew.heardWrecks { r | events = [ wrecked ] }))
                        , \_ -> Expect.equal Wreck.pieceCount (List.length heard.debris)
                        , \_ ->
                            Expect.equal True
                                (List.all
                                    (\piece ->
                                        case piece.look of
                                            Wreck.ShipPart (Wreck.RemoteShip "vehicle:abc") _ ->
                                                True

                                            _ ->
                                                False
                                    )
                                    heard.debris
                                )
                        ]
                        ()
            ]
        , describe "Cannons and other players"
            [ test "a cannonball can hit another player's ship" <|
                \_ ->
                    let
                        mate =
                            player 2 False

                        here =
                            vec3 0 6 0

                        base =
                            sail (Just (room JoinedPlayer 1 InRace [ player 1 False, { mate | position = here } ]))

                        ball =
                            { id = 1, sourceSlot = 1, position = here, velocity = vec3 0 5 0, age = 0 }
                    in
                    frame { base | cannonballs = [ ball ] }
                        |> .cannonballs
                        |> List.length
                        |> Expect.equal 0
            , test "in a room a cannonball still sinks a pirate" <|
                \_ ->
                    let
                        base =
                            frames 200 (sail (Just (room JoinedPlayer 1 InRace [ player 1 False, player 2 False ])))
                    in
                    case base.pirates of
                        p :: _ ->
                            let
                                -- A ball comes down on the pirate each frame
                                -- until it has taken enough hits to sink.
                                hit m =
                                    let
                                        at =
                                            (Pirates.stateAt (m.simTime + 0.02) p).position

                                        ball =
                                            { id = 99, sourceSlot = 1, position = Math.Vector3.add at (vec3 0 1.5 0), velocity = vec3 0 0 0, age = 0 }
                                    in
                                    frame { m | cannonballs = [ ball ] }
                            in
                            List.foldl (\_ m -> hit m) base (List.range 1 Pirates.hitsToSink)
                                |> .piratesSunk
                                |> Expect.equal [ p.id ]

                        [] ->
                            Expect.fail "no pirates in the room"
            , test "in a room the pirates come from the room: sailing again keeps them" <|
                \_ ->
                    let
                        inRoom =
                            sail (Just (room JoinedPlayer 1 InRace [ player 1 False, player 2 False ]))
                    in
                    Expect.equal inRoom.pirates (Tuple.first (Sail.update RestartCourse inRoom)).pirates
            ]
        , describe "Sailing alone"
            [ test "alone there is no crew clock" <|
                \_ ->
                    (frames 300 (sail Nothing)).crewClock
                        |> Expect.equal 0
            , test "alone the boat sails immediately" <|
                \_ ->
                    (frames 300 (sail Nothing)).progress.elapsedSeconds
                        |> Expect.greaterThan 2.5
            ]
        ]
