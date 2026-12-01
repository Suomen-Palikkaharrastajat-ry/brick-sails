module RoomFieldTest exposing (suite)

{-| The shipyard's room field ("Huoneen koodi tai linkki"): it is empty again
after the player comes back from a voyage, and a room QR code scanned with its
camera button fills it with the room code, from a room link or a bare code.
-}

import Expect
import I18n
import Main exposing (Flags, Model, Msg(..))
import Pages.Sail as Sail
import Sails.Editor as Editor
import Sails.I18n as T
import Sails.Room as Room
import Sails.Types exposing (ViewMode(..))
import Test exposing (Test, describe, test)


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


start : Model
start =
    Tuple.first (Main.init flags)


run : List Msg -> Model -> Model
run msgs model =
    List.foldl (\msg m -> Tuple.first (Main.update msg m)) model msgs


{-| A room code typed into the field, then a solo voyage.
-}
sailingWithCode : Model
sailingWithCode =
    run [ RoomCodeChanged "ohoi.palikkaharrastajat.fi/#room=abcd12", StartSailing ] start


{-| The shipyard with the ship editor open on the first starter hull.
-}
editorOpen : Model
editorOpen =
    case Editor.bases of
        base :: _ ->
            run [ RoomCodeChanged "KEEP", StartBuild base.id ] start

        [] ->
            start


suite : Test
suite =
    describe "The shipyard's room field"
        [ describe "after a voyage"
            [ test "the field starts empty" <|
                \_ ->
                    Expect.equal "" start.roomCodeInput
            , test "a typed room link keeps its room code while sailing" <|
                \_ ->
                    Expect.equal ( ViewSailing, "ABCD12" ) ( sailingWithCode.viewMode, sailingWithCode.roomCodeInput )
            , test "back to the shipyard from the voyage empties the field" <|
                \_ ->
                    let
                        back =
                            run [ SailMessage Sail.ReturnToShipyard ] sailingWithCode
                    in
                    Expect.equal ( ViewShipyard, "" ) ( back.viewMode, back.roomCodeInput )
            , test "a new map from the finish screen empties the field" <|
                \_ ->
                    let
                        back =
                            run [ SailMessage Sail.NewMap ] sailingWithCode
                    in
                    Expect.equal ( ViewShipyard, "" ) ( back.viewMode, back.roomCodeInput )
            , test "the field can be filled again after coming back" <|
                \_ ->
                    Expect.equal "WXYZ"
                        (run [ ReturnToShipyard, RoomCodeChanged "wxyz" ] sailingWithCode).roomCodeInput
            ]
        , describe "filled by a scanned QR code"
            [ test "a room link fills the field with its code" <|
                \_ ->
                    Expect.equal "QWER42"
                        (run [ ScanRoomCode, QrCodeScanned "https://ohoi.palikkaharrastajat.fi/#room=QWER42" ] start).roomCodeInput
            , test "a bare room code fills the field" <|
                \_ ->
                    Expect.equal "ROOM7"
                        (run [ QrCodeScanned " room7 " ] start).roomCodeInput
            , test "a scan replaces a code already in the field" <|
                \_ ->
                    Expect.equal "NEW1"
                        (run [ RoomCodeChanged "OLD1", QrCodeScanned "https://ohoi.palikkaharrastajat.fi/#join=new1" ] start).roomCodeInput
            , test "text with no room code leaves the field and says so" <|
                \_ ->
                    let
                        after =
                            run [ RoomCodeChanged "KEEP", QrCodeScanned "hello there, sailor!" ] start
                    in
                    Expect.equal ( "KEEP", Just (T.qrScanNotARoom I18n.En) ) ( after.roomCodeInput, after.loadError )
            , test "a scan with the editor open goes to the editor and leaves the field" <|
                \_ ->
                    let
                        after =
                            run [ QrCodeScanned "https://ohoi.palikkaharrastajat.fi/#room=QWER42" ] editorOpen
                    in
                    Expect.equal ( True, True, "KEEP" )
                        ( editorOpen.builder /= Nothing, after.builder /= Nothing, after.roomCodeInput )
            , test "a ship link scanned on the shipyard leaves the field and says nothing" <|
                \_ ->
                    let
                        after =
                            run [ RoomCodeChanged "KEEP", QrCodeScanned "https://ohoi.palikkaharrastajat.fi/#b/eJwLyc9LTVEoSc0rAQAZmQRw" ] start
                    in
                    Expect.equal ( "KEEP", Nothing ) ( after.roomCodeInput, after.loadError )
            , test "a room link of another app leaves the field and says so" <|
                \_ ->
                    let
                        after =
                            run [ RoomCodeChanged "KEEP", QrCodeScanned "https://kaupunki.palikkaharrastajat.fi/#room=ABCD" ] start
                    in
                    Expect.equal ( "KEEP", Just (T.qrScanNotARoom I18n.En) ) ( after.roomCodeInput, after.loadError )
            , test "a scan while sailing does not touch the field" <|
                \_ ->
                    Expect.equal "ABCD12"
                        (run [ QrCodeScanned "ZZZZ" ] sailingWithCode).roomCodeInput
            ]
        , describe "the room code in a scanned code (Sails.Room.scannedRoomCode)"
            [ test "a room link" <|
                \_ ->
                    Expect.equal (Just "ABCD") (Room.scannedRoomCode "https://ohoi.palikkaharrastajat.fi/#room=abcd")
            , test "a room link with other parts after the code" <|
                \_ ->
                    Expect.equal (Just "ABCD") (Room.scannedRoomCode "https://ohoi.palikkaharrastajat.fi/#room=ABCD&map=x")
            , test "a bare hash" <|
                \_ ->
                    Expect.equal (Just "ABCD") (Room.scannedRoomCode "#room=ABCD")
            , test "a bare code" <|
                \_ ->
                    Expect.equal (Just "A1B2C3") (Room.scannedRoomCode "a1b2c3")
            , test "a ship build link is not a room" <|
                \_ ->
                    Expect.equal Nothing (Room.scannedRoomCode "https://ohoi.palikkaharrastajat.fi/#b/eJwLyc9LTVEoSc0rAQAZmQRw")
            , test "a Brick Racer room is not this game's room" <|
                \_ ->
                    Expect.equal Nothing (Room.scannedRoomCode "https://pienajot.palikkaharrastajat.fi/#room=ABCD")
            , test "a Brick Racer room link without https:// is not this game's room" <|
                \_ ->
                    Expect.equal Nothing (Room.scannedRoomCode "pienajot.palikkaharrastajat.fi/#room=ABCD")
            , test "a Brick Play room link is not this game's room" <|
                \_ ->
                    Expect.equal Nothing (Room.scannedRoomCode "https://rakenna.palikkaharrastajat.fi/#room=ABCD")
            , test "a Brick Play room link without https:// is not this game's room" <|
                \_ ->
                    Expect.equal Nothing (Room.scannedRoomCode "rakenna.palikkaharrastajat.fi/#room=ABCD")
            , test "a Brick City room link is not this game's room" <|
                \_ ->
                    Expect.equal Nothing (Room.scannedRoomCode "https://kaupunki.palikkaharrastajat.fi/#room=ABCD")
            , test "a room link of a host that only starts like this game's is not a room" <|
                \_ ->
                    Expect.equal Nothing (Room.scannedRoomCode "https://ohoi.palikkaharrastajat.fi.example.com/#room=ABCD")
            , test "an own-host room link without https://" <|
                \_ ->
                    Expect.equal (Just "ABCD") (Room.scannedRoomCode "ohoi.palikkaharrastajat.fi/#join=abcd")
            , test "a local dev server room link" <|
                \_ ->
                    Expect.equal (Just "ABCD") (Room.scannedRoomCode "http://localhost:5177/#room=ABCD")
            , test "empty input" <|
                \_ ->
                    Expect.equal Nothing (Room.scannedRoomCode "")
            , test "whitespace only" <|
                \_ ->
                    Expect.equal Nothing (Room.scannedRoomCode "   \n\t ")
            , test "a room link with nothing after room=" <|
                \_ ->
                    Expect.equal Nothing (Room.scannedRoomCode "https://ohoi.palikkaharrastajat.fi/#room=")
            , test "a bare hash with nothing after room=" <|
                \_ ->
                    Expect.equal Nothing (Room.scannedRoomCode "#room=")
            , test "a code too short to be a room" <|
                \_ ->
                    Expect.equal Nothing (Room.scannedRoomCode "AB")
            , test "a link whose userinfo looks like this game's host is not a room" <|
                \_ ->
                    Expect.equal Nothing (Room.scannedRoomCode "https://ohoi.palikkaharrastajat.fi:1@pienajot.palikkaharrastajat.fi/#room=ABCD")
            , test "a host that only ends like this game's is not a room" <|
                \_ ->
                    Expect.equal Nothing (Room.scannedRoomCode "https://evilohoi.palikkaharrastajat.fi/#room=ABCD")
            , test "room= with no # and no host is not a room" <|
                \_ ->
                    Expect.equal Nothing (Room.scannedRoomCode "room=ABCD")
            , test "a bare hash with a code too short to be a room" <|
                \_ ->
                    Expect.equal Nothing (Room.scannedRoomCode "#room=AB")
            , test "a bare hash with a four-character code" <|
                \_ ->
                    Expect.equal (Just "ABCD") (Room.scannedRoomCode "#room=ABCD")
            , test "plain text" <|
                \_ ->
                    Expect.equal Nothing (Room.scannedRoomCode "hello there")
            ]
        ]
