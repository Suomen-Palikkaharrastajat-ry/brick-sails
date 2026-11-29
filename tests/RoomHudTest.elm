module RoomHudTest exposing (suite)

{-| The race HUD of a room game (`Pages.Sail`, `Sails.HUD`): the same minimal
HUD as alone, with one room QR button at the top right. The room code is not
shown in the HUD; the QR button opens a dialog with the room link's QR code
and the readable room code printed under it, which closes from its backdrop
and its close button. Alone there is no QR button.
-}

import Dict
import Expect
import Game.Multiplayer as Multiplayer exposing (Role(..), RoomState)
import Html.Attributes as Attr
import I18n exposing (Language(..))
import Pages.Sail as Sail exposing (SailModel, SailMsg(..))
import QRCode
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.I18n as T
import Sails.QrShare as QrShare
import Svg.Attributes as SA
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector


roomCode : String
roomCode =
    "CREW42"


room : Role -> Multiplayer.RoomStatus -> RoomState
room role status =
    { roomId = roomCode
    , courseId = "island-loop"
    , role = role
    , mySlot = 1
    , status = status
    , countdown = 0
    , players = []
    , maxPlayers = 4
    , events = []
    }


start : Maybe RoomState -> SailModel
start maybeRoom =
    Sail.initSail En Boats.default Archipelago.defaultCourse True Nothing maybeRoom { available = False, enabled = False } 800 600
        |> Sail.setShareBase "https://ohoi.example/"


inRace : SailModel
inRace =
    start (Just (room JoinedPlayer Multiplayer.InRace))


lobbyHost : SailModel
lobbyHost =
    start (Just (room HostCommentator Multiplayer.Lobby))


solo : SailModel
solo =
    start Nothing


toggle : SailModel -> SailModel
toggle m =
    Tuple.first (Sail.update ToggleRoomQr m)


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


testId : String -> Selector.Selector
testId id =
    Selector.attribute (Attr.attribute "data-testid" id)


part : String -> SailModel -> Query.Single SailMsg
part id m =
    view m |> Query.find [ testId id ]


suite : Test
suite =
    describe "Room game HUD"
        [ test "a room game's HUD has the room QR button at the top right" <|
            \_ ->
                part "hud-top-right" inRace
                    |> Query.has [ testId "hud-room-qr", Selector.attribute (Attr.attribute "aria-label" (T.roomQrButton En)) ]
        , test "the QR button opens the room QR dialog" <|
            \_ ->
                part "hud-room-qr" inRace
                    |> Event.simulate Event.click
                    |> Event.expect ToggleRoomQr
        , test "the room code is not shown in a room game's race view while the dialog is closed" <|
            \_ ->
                view inRace |> Query.hasNot [ Selector.text roomCode ]
        , test "nor to the host in the lobby, which keeps only the start button" <|
            \_ ->
                let
                    lobby =
                        start (Just (room HostCommentator Multiplayer.Lobby))
                in
                Expect.all
                    [ Query.hasNot [ Selector.text roomCode ]
                    , Query.has [ testId "host-start", Selector.containing [ Selector.text (T.startRace En) ] ]
                    , Query.hasNot [ Selector.text (T.playerCount En 0 4) ]
                    , Query.hasNot [ Selector.text (T.copyLink En) ]
                    ]
                    (view lobby)
        , test "the race view has no room pill or player name tags" <|
            \_ ->
                view inRace
                    |> Expect.all
                        [ Query.findAll [ testId "player-badge" ] >> Query.count (Expect.equal 0)
                        , Query.findAll [ testId "host-header" ] >> Query.count (Expect.equal 0)
                        , Query.findAll [ Selector.attribute (Attr.attribute "aria-label" (T.copyRoomLink En)) ] >> Query.count (Expect.equal 0)
                        ]
        , describe "The open room QR dialog"
            [ test "shows the readable room code" <|
                \_ ->
                    part "room-qr-room-code" (toggle inRace)
                        |> Query.has [ Selector.text roomCode ]
            , test "shows a QR code" <|
                \_ ->
                    part "room-qr-code" (toggle inRace)
                        |> Query.has [ Selector.tag "svg" ]
            , test "the code is printed below the QR code, in the same panel" <|
                \_ ->
                    part "room-qr-panel" (toggle inRace)
                        |> Query.children []
                        |> Expect.all
                            [ Query.index 1 >> Query.has [ testId "room-qr-code" ]
                            , Query.index 3 >> Query.has [ testId "room-qr-room-code" ]
                            ]
            , test "a click on the backdrop closes it" <|
                \_ ->
                    part "room-qr-backdrop" (toggle inRace)
                        |> Event.simulate Event.click
                        |> Event.expect ToggleRoomQr
            , test "a click on the panel does not close it" <|
                \_ ->
                    part "room-qr-panel" (toggle inRace)
                        |> Event.simulate Event.click
                        |> Event.toResult
                        |> Expect.err
            , test "the panel is not inside the backdrop" <|
                \_ ->
                    part "room-qr-backdrop" (toggle inRace)
                        |> Query.findAll [ testId "room-qr-panel" ]
                        |> Query.count (Expect.equal 0)
            , test "its close button closes it" <|
                \_ ->
                    part "room-qr-close" (toggle inRace)
                        |> Event.simulate Event.click
                        |> Event.expect ToggleRoomQr
            , test "its copy button copies the room link" <|
                \_ ->
                    part "room-qr-copy" (toggle inRace)
                        |> Event.simulate Event.click
                        |> Event.expect CopyShareUrl
            , test "the close message shuts it" <|
                \_ ->
                    view (toggle (toggle inRace))
                        |> Query.findAll [ testId "room-qr-modal" ]
                        |> Query.count (Expect.equal 0)
            , test "its QR code encodes the room link" <|
                \_ ->
                    case QRCode.fromStringWith QRCode.Low (QrShare.shareUrl "https://ohoi.example/" ("#room=" ++ roomCode)) of
                        Ok qr ->
                            part "room-qr-code" (toggle inRace)
                                |> Query.contains [ QRCode.toSvg [ SA.width "100%", SA.height "100%" ] qr ]

                        Err _ ->
                            Expect.fail "the room link does not encode as a QR code"
            , test "a restart shuts it" <|
                \_ ->
                    view (Tuple.first (Sail.update RestartCourse (toggle inRace)))
                        |> Query.findAll [ testId "room-qr-modal" ]
                        |> Query.count (Expect.equal 0)
            , test "hides the host's start button and the lobby roster while open" <|
                \_ ->
                    view (toggle lobbyHost)
                        |> Expect.all
                            [ Query.has [ testId "room-qr-modal" ]
                            , Query.findAll [ testId "host-start" ] >> Query.count (Expect.equal 0)
                            , Query.findAll [ testId "lobby-roster" ] >> Query.count (Expect.equal 0)
                            ]
            , test "the host's start button and the lobby roster are back once it is closed" <|
                \_ ->
                    view (toggle (toggle lobbyHost))
                        |> Expect.all
                            [ Query.has [ testId "host-start" ]
                            , Query.has [ testId "lobby-roster" ]
                            ]
            , test "opening the help shuts it" <|
                \_ ->
                    view (Tuple.first (Sail.update ToggleHelp (toggle inRace)))
                        |> Query.findAll [ testId "room-qr-modal" ]
                        |> Query.count (Expect.equal 0)
            ]
        , describe "Solo play"
            [ test "has no room QR button" <|
                \_ ->
                    view solo
                        |> Query.findAll [ testId "hud-room-qr" ]
                        |> Query.count (Expect.equal 0)
            , test "keeps the mute button, with no help button" <|
                \_ ->
                    part "hud-top-right" solo
                        |> Expect.all
                            [ Query.has [ testId "hud-mute" ]
                            , Query.findAll [ testId "hud-help" ] >> Query.count (Expect.equal 0)
                            ]
            , test "the H and ? keys open the help and close it again" <|
                \_ ->
                    let
                        press code m =
                            Tuple.first (Sail.update (KeyDown code) m)
                    in
                    Expect.all
                        [ \_ -> view (press "KeyH" solo) |> Query.has [ testId "help-panel" ]
                        , \_ -> view (press "Slash" solo) |> Query.has [ testId "help-panel" ]
                        , \_ -> view (press "KeyH" (press "KeyH" solo)) |> Query.findAll [ testId "help-panel" ] |> Query.count (Expect.equal 0)
                        ]
                        ()
            , test "opens no room QR dialog" <|
                \_ ->
                    view (toggle solo)
                        |> Query.findAll [ testId "room-qr-modal" ]
                        |> Query.count (Expect.equal 0)
            ]
        ]
