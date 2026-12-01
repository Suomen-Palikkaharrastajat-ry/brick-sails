module Sails.Room exposing (RoomUpdate(..), fromPort, isOwnLink, ownHosts, scannedRoomCode)

{-| Multiplayer room update decoding and QR-scanned room-code validation for
Brick Sails (`Game.Room`).
-}

import Game.Multiplayer exposing (RoomState)
import Game.Room as SharedRoom
import Json.Decode as Decode
import Sails.QrShare as QrShare


{-| A room this page is in, no room, or an unreadable port payload.
-}
type RoomUpdate
    = InRoom RoomState
    | NoRoom
    | Unreadable


{-| Read a `multiplayerRoomStateChanged` port payload.
-}
fromPort : Decode.Value -> RoomUpdate
fromPort raw =
    case SharedRoom.fromPort raw of
        SharedRoom.InRoom room ->
            InRoom room

        SharedRoom.NoRoom ->
            NoRoom

        SharedRoom.Unreadable ->
            Unreadable


{-| The hosts whose room links are this game's: the public site and the local
dev server.
-}
ownHosts : List String
ownHosts =
    [ "ohoi.palikkaharrastajat.fi", "localhost" ]


{-| Whether a scanned link targets one of `ownHosts` (or a bare `#` fragment).
-}
isOwnLink : String -> Bool
isOwnLink =
    SharedRoom.isOwnLink ownHosts


{-| Extract a room code from a scanned QR code (bare code or own-host link).
-}
scannedRoomCode : String -> Maybe String
scannedRoomCode =
    SharedRoom.scannedRoomCode ownHosts QrShare.scanConfig
