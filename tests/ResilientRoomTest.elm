module ResilientRoomTest exposing (suite)

{-| A resilient room (`runtime/multiplayer.js` with `resilient: true`): the
connection banner of the sail page, the greyed seat of a crewmate who
dropped out, the change-of-host toasts, and a change of host in the middle
of a voyage, which changes the room's `role` but keeps this page's seat
(`mySlot`) and so its faction, course and progress.
-}

import Dict
import Expect
import Game.Gamepad as Gamepad
import Game.MapParams as MapParams
import Game.Multiplayer as Multiplayer exposing (Connection, ConnectionState(..), RemotePlayer, Role(..), RoleChange(..), RoomState, RoomStatus(..))
import Html.Attributes as Attr
import I18n exposing (Language(..))
import Json.Encode as Encode
import Main exposing (Flags, Model, Msg)
import Math.Vector3 exposing (vec3)
import Pages.Sail as Sail exposing (SailModel, SailMsg(..))
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.I18n as T
import Sails.Physics as Physics
import Sails.Toast as Toast exposing (Toast(..))
import Sails.Types exposing (ViewMode(..))
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector


player : Int -> RemotePlayer
player slot =
    { slot = slot
    , id = "p" ++ String.fromInt slot
    , name = "Sailor " ++ String.fromInt slot
    , vehicleId = ""
    , vehicleReady = True
    , vehicleLoaded = True
    , position = vec3 0 0 (toFloat slot * 1000)
    , rotation = vec3 0 0 0
    , speed = 0
    , progress = 0
    , finished = False
    , finishTime = Nothing
    }


{-| A room of three crewmates, seen from seat `mySlot` as `role`.
-}
room : Role -> Int -> RoomState
room role mySlot =
    { roomId = "CREW42"
    , courseId = "island-loop"
    , role = role
    , mySlot = mySlot
    , status = Lobby
    , countdown = 0
    , players = List.map player [ 1, 2, 3 ]
    , maxPlayers = 4
    , events = []
    }


connection : ConnectionState -> RoleChange -> Connection
connection state change =
    { roomId = "CREW42"
    , state = state
    , hostSlot = 1
    , hostName = "Sailor 1"
    , deadlineMs = Nothing
    , seats =
        [ { slot = 1, name = "Sailor 1", connected = True }
        , { slot = 2, name = "Sailor 2", connected = True }
        , { slot = 3, name = "Sailor 3", connected = True }
        ]
    , change = change
    , changeName = "Sailor 2"
    }


sail : Maybe RoomState -> SailModel
sail maybeRoom =
    Sail.initSail En Boats.default Archipelago.defaultCourse True maybeRoom { available = False, enabled = False } 800 600


step : SailMsg -> SailModel -> SailModel
step msg model =
    Tuple.first (Sail.update msg model)


frames : Int -> SailModel -> SailModel
frames n model =
    List.foldl (\_ m -> step (Tick 20) m) model (List.range 1 n)


view : SailModel -> Query.Single SailMsg
view m =
    Sail.viewSail m
        { onReturnToShipyard = ReturnToShipyard
        , onRestartCourse = RestartCourse
        , onNewMap = NewMap
        , meshFor = \_ -> Nothing
        , remoteShip = \_ -> { mesh = Nothing, loading = False }
        , props = Dict.empty
        }
        |> Query.fromHtml


toastOf : SailModel -> Maybe Toast
toastOf m =
    Maybe.map Tuple.first m.toast


{-| The voyage that matters across a change of host: the faction, the course,
the progress and the time at sea.
-}
voyage : SailModel -> ( Sails.Types.Faction, String, Float )
voyage m =
    ( m.playerFaction, m.course.id, m.simTime )


flags : Flags
flags =
    { savedAudioMuted = True
    , savedLeaderboardJson = ""
    , ldrawBase = "https://catalog.palikkaharrastajat.fi/raw"
    , ldrawFallbackBase = "https://catalog.palikkaharrastajat.fi/raw"
    , initialHash = ""
    , predecodedInitialBytes = Nothing
    , language = "en"
    , supportsPointerEvents = True
    , baseUrl = "https://ohoi.palikkaharrastajat.fi/"
    , reducedMotion = False
    }


run : List Msg -> Model -> Model
run msgs model =
    List.foldl (\msg m -> Tuple.first (Main.update msg m)) model msgs


{-| A room state as `multiplayerRoomStateChanged` sends it.
-}
roomJson : String -> Int -> Encode.Value
roomJson role mySlot =
    roomJsonOn "" role mySlot


{-| A room state on the host's map `courseId` ("" for none).
-}
roomJsonOn : String -> String -> Int -> Encode.Value
roomJsonOn courseId role mySlot =
    Encode.object
        [ ( "roomId", Encode.string "CREW42" )
        , ( "courseId", Encode.string courseId )
        , ( "role", Encode.string role )
        , ( "mySlot", Encode.int mySlot )
        , ( "status", Encode.string "lobby" )
        , ( "countdown", Encode.int 3 )
        , ( "maxPlayers", Encode.int 4 )
        , ( "players", Encode.list identity [] )
        , ( "events", Encode.list identity [] )
        ]


{-| The state of no room that `leaveMultiplayerRoom` answers with.
-}
noRoomJson : Encode.Value
noRoomJson =
    Encode.object
        [ ( "roomId", Encode.string "" )
        , ( "role", Encode.string "" )
        , ( "mySlot", Encode.int 1 )
        , ( "status", Encode.string "lobby" )
        , ( "countdown", Encode.int 3 )
        , ( "maxPlayers", Encode.int 4 )
        , ( "players", Encode.list identity [] )
        , ( "events", Encode.list identity [] )
        ]


hostLostJson : Encode.Value
hostLostJson =
    Encode.object
        [ ( "roomId", Encode.string "CREW42" )
        , ( "state", Encode.string "host_lost" )
        , ( "deadlineMs", Encode.float 61000 )
        ]


pad : Gamepad.State
pad =
    let
        empty =
            Gamepad.empty
    in
    { empty | connected = True }


pressed : (Gamepad.Edges -> Gamepad.Edges) -> Gamepad.Edges
pressed press =
    press Gamepad.noEdges


connectionJson : String -> String -> Encode.Value
connectionJson state change =
    Encode.object
        [ ( "roomId", Encode.string "CREW42" )
        , ( "state", Encode.string state )
        , ( "hostSlot", Encode.int 2 )
        , ( "hostName", Encode.string "Sailor 2" )
        , ( "change", Encode.string change )
        , ( "changeName", Encode.string "Sailor 2" )
        ]


sailOf : Model -> Maybe SailModel
sailOf model =
    model.sailModel


suite : Test
suite =
    describe "Resilient rooms"
        [ describe "A change of host keeps the seat's voyage"
            [ test "a crewmate who takes the room over keeps its faction, course and progress" <|
                \_ ->
                    let
                        before =
                            frames 50 (sail (Just (room JoinedPlayer 2)))

                        after =
                            before
                                |> step (UpdateMultiplayerRoom (room HostCommentator 2))
                                |> step (UpdateMultiplayerConnection (connection Connected BecameHost))
                    in
                    Expect.all
                        [ \_ -> Expect.equal (voyage before) (voyage after)
                        , \_ -> Expect.equal (Physics.factionForSlot 2) after.playerFaction
                        , \_ -> Expect.equal (Just HostCommentator) (Maybe.map .role after.multiplayer)
                        ]
                        ()
            , test "a reloaded host that rejoins as a player in its seat gets the seat's faction and course back" <|
                \_ ->
                    let
                        asHost =
                            sail (Just (room HostCommentator 1))

                        rejoined =
                            sail (Just (room JoinedPlayer 1))
                    in
                    Expect.equal ( asHost.playerFaction, asHost.course ) ( rejoined.playerFaction, rejoined.course )
            , test "a new host in seat 3 keeps seat 3's faction, not the old host's" <|
                \_ ->
                    (sail (Just (room JoinedPlayer 3))
                        |> step (UpdateMultiplayerRoom (room HostCommentator 3))
                    ).playerFaction
                        |> Expect.equal (Physics.factionForSlot 3)
            , test "a host that becomes a player again keeps its voyage" <|
                \_ ->
                    let
                        before =
                            frames 30 (sail (Just (room HostCommentator 1)))

                        after =
                            before
                                |> step (UpdateMultiplayerRoom (room JoinedPlayer 1))
                                |> step (UpdateMultiplayerConnection (connection Connected RejoinedAsPlayer))
                    in
                    Expect.equal (voyage before) (voyage after)
            , test "in the game, a change of role mid-voyage does not restart the voyage" <|
                \_ ->
                    let
                        sailing =
                            run [ Main.MultiplayerRoomChanged (roomJson "player" 2) ] (Tuple.first (Main.init flags))
                                |> run (List.repeat 20 (Main.SailMessage (Tick 20)))

                        taken =
                            run
                                [ Main.MultiplayerConnectionChanged (connectionJson "migrating" "none")
                                , Main.MultiplayerRoomChanged (roomJson "host" 2)
                                , Main.MultiplayerConnectionChanged (connectionJson "connected" "became_host")
                                ]
                                sailing
                    in
                    Expect.all
                        [ \_ -> Expect.equal ViewSailing taken.viewMode
                        , \_ -> Expect.equal (Maybe.map voyage (sailOf sailing)) (Maybe.map voyage (sailOf taken))
                        , \_ -> Expect.equal (Just (Physics.factionForSlot 2)) (Maybe.map .playerFaction (sailOf taken))
                        , \_ -> Expect.equal (Just (Just (NowHosting "CREW42"))) (Maybe.map toastOf (sailOf taken))
                        ]
                        ()
            , test "a connection that arrives before the room is handed to the voyage it opens" <|
                \_ ->
                    run
                        [ Main.MultiplayerConnectionChanged (connectionJson "connected" "rejoined_as_player")
                        , Main.MultiplayerRoomChanged (roomJson "player" 1)
                        ]
                        (Tuple.first (Main.init flags))
                        |> sailOf
                        |> Maybe.map (\s -> ( s.connection.change, toastOf s ))
                        |> Expect.equal (Just ( RejoinedAsPlayer, Just (RejoinedCrew "Sailor 2") ))
            ]
        , describe "Leaving the room"
            [ test "the state of no room clears the connection of the game and of the voyage" <|
                \_ ->
                    let
                        left =
                            run
                                [ Main.MultiplayerRoomChanged (roomJson "player" 2)
                                , Main.MultiplayerConnectionChanged hostLostJson
                                , Main.MultiplayerRoomChanged noRoomJson
                                ]
                                (Tuple.first (Main.init flags))
                    in
                    Expect.equal
                        ( Multiplayer.emptyConnection, Just ( Nothing, Multiplayer.emptyConnection, Nothing ) )
                        ( left.connection, Maybe.map (\v -> ( v.multiplayer, v.connection, toastOf v )) (sailOf left) )
            , test "the voyage sails on after the room is left" <|
                \_ ->
                    run
                        [ Main.MultiplayerRoomChanged (roomJson "player" 2)
                        , Main.MultiplayerConnectionChanged hostLostJson
                        , Main.SailMessage ContinueSolo
                        , Main.MultiplayerRoomChanged noRoomJson
                        ]
                        (Tuple.first (Main.init flags))
                        |> .viewMode
                        |> Expect.equal ViewSailing
            , test "a voyage out of its room has no connection and so no banner" <|
                \_ ->
                    sail (Just (room JoinedPlayer 2))
                        |> step (UpdateMultiplayerConnection (connection HostLost NoChange))
                        |> Sail.leaveRoom
                        |> (\m -> ( m.multiplayer, m.connection ))
                        |> Expect.equal ( Nothing, Multiplayer.emptyConnection )
            , test "back to the boats clears the connection" <|
                \_ ->
                    run
                        [ Main.MultiplayerRoomChanged (roomJson "player" 2)
                        , Main.MultiplayerConnectionChanged hostLostJson
                        , Main.ReturnToShipyard
                        ]
                        (Tuple.first (Main.init flags))
                        |> .connection
                        |> Expect.equal Multiplayer.emptyConnection
            ]
        , describe "The banner's controller buttons"
            [ test "Start continues solo while the host is lost" <|
                \_ ->
                    step (UpdateMultiplayerConnection (connection HostLost NoChange)) (sail (Just (room JoinedPlayer 2)))
                        |> Sail.connectionPadAction (pressed (\e -> { e | start = True }))
                        |> Expect.equal (Just ContinueSolo)
            , test "Back leaves for the boats while the host is lost" <|
                \_ ->
                    step (UpdateMultiplayerConnection (connection HostLost NoChange)) (sail (Just (room JoinedPlayer 2)))
                        |> Sail.connectionPadAction (pressed (\e -> { e | back = True }))
                        |> Expect.equal (Just ReturnToShipyard)
            , test "Back leaves and Start continues solo while this page takes the room over" <|
                \_ ->
                    let
                        migrating =
                            step (UpdateMultiplayerConnection (connection Migrating NoChange)) (sail (Just (room JoinedPlayer 2)))
                    in
                    Expect.equal ( Just ReturnToShipyard, Just ContinueSolo )
                        ( Sail.connectionPadAction (pressed (\e -> { e | back = True })) migrating
                        , Sail.connectionPadAction (pressed (\e -> { e | start = True })) migrating
                        )
            , test "while all is well the buttons do what they always do" <|
                \_ ->
                    step (UpdateMultiplayerConnection (connection Connected NoChange)) (sail (Just (room JoinedPlayer 2)))
                        |> Sail.connectionPadAction (pressed (\e -> { e | start = True }))
                        |> Expect.equal Nothing
            , test "out of a room the buttons do what they always do" <|
                \_ ->
                    step (UpdateMultiplayerConnection (connection HostLost NoChange)) (sail Nothing)
                        |> Sail.connectionPadAction (pressed (\e -> { e | back = True }))
                        |> Expect.equal Nothing
            , test "with a controller connected the banner shows the controller's buttons" <|
                \_ ->
                    sail (Just (room JoinedPlayer 2))
                        |> step (UpdateMultiplayerConnection (connection HostLost NoChange))
                        |> (\m -> { m | gamepad = pad })
                        |> view
                        |> Query.find [ Selector.classes [ "top-14", "inset-x-0" ] ]
                        |> Expect.all
                            [ Query.has [ Selector.attribute (Attr.attribute "data-xbox-hint" "Start") ]
                            , Query.has [ Selector.attribute (Attr.attribute "data-xbox-hint" "View") ]
                            ]
            , test "without a controller the banner shows no controller buttons" <|
                \_ ->
                    sail (Just (room JoinedPlayer 2))
                        |> step (UpdateMultiplayerConnection (connection HostLost NoChange))
                        |> view
                        |> Query.find [ Selector.classes [ "top-14", "inset-x-0" ] ]
                        |> Query.hasNot [ Selector.attribute (Attr.attribute "data-xbox-hint" "Start") ]
            , test "Start while the host is lost does not open the help" <|
                \_ ->
                    step (UpdateMultiplayerConnection (connection HostLost NoChange)) (sail (Just (room JoinedPlayer 2)))
                        |> step (GamepadInput pad (pressed (\e -> { e | start = True })))
                        |> .showHelp
                        |> Expect.equal False
            ]
        , describe "Change-of-host toasts"
            [ test "a second crewmate taking the room over is announced too" <|
                \_ ->
                    let
                        first =
                            step (UpdateMultiplayerConnection (connection Connected HostChanged)) (sail (Just (room JoinedPlayer 3)))

                        c =
                            connection Connected HostChanged
                    in
                    toastOf (step (UpdateMultiplayerConnection { c | changeName = "Sailor 4" }) { first | toast = Nothing })
                        |> Expect.equal (Just (NewHost "Sailor 4"))
            , test "a voyage rebuilt for the host's map does not announce the change of host again" <|
                \_ ->
                    let
                        otherMap =
                            MapParams.toCode { biome = MapParams.Desert, season = MapParams.Winter, weather = MapParams.Snow, seed = 4242 }
                    in
                    run
                        [ Main.MultiplayerRoomChanged (roomJson "player" 2)
                        , Main.MultiplayerConnectionChanged (connectionJson "connected" "host_changed")
                        , Main.MultiplayerRoomChanged (roomJsonOn otherMap "player" 2)
                        ]
                        (Tuple.first (Main.init flags))
                        |> sailOf
                        |> Maybe.map toastOf
                        |> Expect.equal (Just Nothing)
            , test "this page taking the room over shows the now-hosting toast" <|
                \_ ->
                    toastOf (step (UpdateMultiplayerConnection (connection Connected BecameHost)) (sail (Just (room HostCommentator 2))))
                        |> Expect.equal (Just (NowHosting "CREW42"))
            , test "another crewmate taking the room over shows the new-host toast" <|
                \_ ->
                    toastOf (step (UpdateMultiplayerConnection (connection Connected HostChanged)) (sail (Just (room JoinedPlayer 3))))
                        |> Expect.equal (Just (NewHost "Sailor 2"))
            , test "the same change sent again is not announced again" <|
                \_ ->
                    let
                        announced =
                            step (UpdateMultiplayerConnection (connection Connected HostChanged)) (sail (Just (room JoinedPlayer 3)))
                    in
                    toastOf (step (UpdateMultiplayerConnection (connection Connected HostChanged)) { announced | toast = Nothing })
                        |> Expect.equal Nothing
            , test "the change-of-host toasts are iconized" <|
                \_ ->
                    [ NowHosting "CREW42", NewHost "Sailor 2", RejoinedCrew "Sailor 2" ]
                        |> List.all Toast.isIconized
                        |> Expect.equal True
            , test "no change of host, no toast" <|
                \_ ->
                    Toast.roleChange (connection Connected NoChange) |> Expect.equal Nothing
            ]
        , describe "The connection banner"
            [ test "a lost host shows the banner with its Continue solo button" <|
                \_ ->
                    step (UpdateMultiplayerConnection (connection HostLost NoChange)) (sail (Just (room JoinedPlayer 2)))
                        |> view
                        |> Query.find [ Selector.tag "button", Selector.containing [ Selector.text (T.continueSolo En) ] ]
                        |> Event.simulate Event.click
                        |> Event.expect ContinueSolo
            , test "the banner's Leave goes back to the boats" <|
                \_ ->
                    step (UpdateMultiplayerConnection (connection HostLost NoChange)) (sail (Just (room JoinedPlayer 2)))
                        |> view
                        |> Query.find [ Selector.tag "button", Selector.containing [ Selector.text "Leave room" ] ]
                        |> Event.simulate Event.click
                        |> Event.expect ReturnToShipyard
            , test "while this page takes the room over the banner offers Continue solo" <|
                \_ ->
                    step (UpdateMultiplayerConnection (connection Migrating NoChange)) (sail (Just (room JoinedPlayer 2)))
                        |> view
                        |> Query.find [ Selector.tag "button", Selector.containing [ Selector.text (T.continueSolo En) ] ]
                        |> Event.simulate Event.click
                        |> Event.expect ContinueSolo
            , test "while this page takes the room over the banner's Leave goes back to the boats" <|
                \_ ->
                    step (UpdateMultiplayerConnection (connection Migrating NoChange)) (sail (Just (room JoinedPlayer 2)))
                        |> view
                        |> Query.find [ Selector.tag "button", Selector.containing [ Selector.text "Leave room" ] ]
                        |> Event.simulate Event.click
                        |> Event.expect ReturnToShipyard
            , test "the voyage sails on after the room is left mid-takeover" <|
                \_ ->
                    run
                        [ Main.MultiplayerRoomChanged (roomJson "player" 2)
                        , Main.MultiplayerConnectionChanged (connectionJson "migrating" "none")
                        , Main.SailMessage ContinueSolo
                        , Main.MultiplayerRoomChanged noRoomJson
                        ]
                        (Tuple.first (Main.init flags))
                        |> (\m -> ( m.viewMode, m.connection, Maybe.map .multiplayer (sailOf m) ))
                        |> Expect.equal ( ViewSailing, Multiplayer.emptyConnection, Just Nothing )
            , test "the lost host's banner counts down to its deadline" <|
                \_ ->
                    let
                        lost =
                            connection HostLost NoChange
                    in
                    sail (Just (room JoinedPlayer 2))
                        |> step (UpdateMultiplayerConnection { lost | deadlineMs = Just 61000 })
                        |> step (ConnectionClock 1000)
                        |> view
                        |> Query.has [ Selector.text (T.connectionHostLost En ++ " 1:00") ]
            , test "the banner sits across the top while the host is lost" <|
                \_ ->
                    step (UpdateMultiplayerConnection (connection HostLost NoChange)) (sail (Just (room JoinedPlayer 2)))
                        |> view
                        |> Query.findAll [ Selector.classes [ "top-14", "inset-x-0" ] ]
                        |> Query.count (Expect.equal 1)
            , test "a room reconnecting says so" <|
                \_ ->
                    step (UpdateMultiplayerConnection (connection Reconnecting NoChange)) (sail (Just (room HostCommentator 1)))
                        |> view
                        |> Query.has [ Selector.text (T.connectionReconnecting En) ]
            , test "a change of host is a toast, not a banner too" <|
                \_ ->
                    step (UpdateMultiplayerConnection (connection Connected HostChanged)) (sail (Just (room JoinedPlayer 3)))
                        |> view
                        |> Query.findAll [ Selector.classes [ "top-14", "inset-x-0" ] ]
                        |> Query.count (Expect.equal 0)
            , test "out of a room there is no banner" <|
                \_ ->
                    step (UpdateMultiplayerConnection (connection HostLost NoChange)) (sail Nothing)
                        |> view
                        |> Query.hasNot [ Selector.text (T.continueSolo En) ]
            ]
        , describe "The lobby roster"
            [ test "a crewmate who dropped out is greyed and marked reconnecting" <|
                \_ ->
                    let
                        c =
                            connection Connected NoChange

                        dropped =
                            { c | seats = [ { slot = 1, name = "Sailor 1", connected = True }, { slot = 2, name = "Sailor 2", connected = False } ] }
                    in
                    step (UpdateMultiplayerConnection dropped) (sail (Just (room JoinedPlayer 1)))
                        |> view
                        |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "roster-seat-dropped") ]
                        |> Query.has [ Selector.text ("Sailor 2 · " ++ T.seatReconnecting En) ]
            , test "connected crewmates are not greyed" <|
                \_ ->
                    step (UpdateMultiplayerConnection (connection Connected NoChange)) (sail (Just (room JoinedPlayer 1)))
                        |> view
                        |> Query.findAll [ Selector.attribute (Attr.attribute "data-testid" "roster-seat-dropped") ]
                        |> Query.count (Expect.equal 0)
            ]
        ]
