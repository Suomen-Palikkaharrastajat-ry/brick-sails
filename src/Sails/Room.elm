module Sails.Room exposing (RoomUpdate(..), fromPort, scannedRoomCode)

{-| What a `multiplayerRoomStateChanged` message from `runtime/multiplayer.js`
tells this game about its online room, and the room code in a scanned QR
code (`scannedRoomCode`).
-}

import Char
import Game.Multiplayer as Multiplayer exposing (RoomState)
import Json.Decode as Decode
import Sails.QrShare as QrShare


{-| A room this page is in, no room (the page has left it, or never was in
one), or a message that cannot be read.
-}
type RoomUpdate
    = InRoom RoomState
    | NoRoom
    | Unreadable


{-| Read a room state message. One with no room code is `NoRoom`:
`runtime/multiplayer.js` sends it after `leaveMultiplayerRoom` (an empty room
id and role), and it decodes as a room all the same. Taking it for one sent the
player straight back to sailing in a room with code "" after they left a
course, and Exit only sent the same message back.
-}
fromPort : Decode.Value -> RoomUpdate
fromPort raw =
    case Decode.decodeValue Multiplayer.decodeRoomState raw of
        Ok room ->
            if String.isEmpty (String.trim room.roomId) then
                NoRoom

            else
                InRoom room

        Err _ ->
            Unreadable


{-| The room code in a scanned QR code, for the shipyard's room field: a room
link of this game (`#room=CODE`, or `join=CODE`, as `runtime/game-runtime.js`
auto-joins) or a bare room code (4 to 12 letters and digits). The code is
normalised by `Multiplayer.roomCodeFrom`, as a typed one is. A code from a
link must be 4 to 12 letters and digits too.

A room link is taken only from this game's own host (`ownHosts`), with or
without `https://`, or with no host at all (`#room=CODE`). There is none in a
ship build link (the shared boot code loads that ship itself), a link from any
other host (a Brick Racer, Brick Play or Brick City room is not this game's),
or any other text.

-}
scannedRoomCode : String -> Maybe String
scannedRoomCode raw =
    let
        trimmed =
            String.trim raw

        roomSegment =
            trimmed
                |> String.split "#"
                |> List.concatMap (String.split "?")
                |> List.concatMap (String.split "&")
                |> List.filter
                    (\seg ->
                        let
                            lower =
                                String.toLower (String.trim seg)
                        in
                        String.startsWith "room=" lower || String.startsWith "join=" lower
                    )
                |> List.head

        isRoomCode code =
            String.length code >= 4 && String.length code <= 12 && String.all Char.isAlphaNum code

        linkCode seg =
            let
                code =
                    String.split "=" seg |> List.drop 1 |> String.join "=" |> String.trim
            in
            if isRoomCode code then
                Just (Multiplayer.roomCodeFrom code)

            else
                Nothing
    in
    case QrShare.parseScanned trimmed of
        Ok _ ->
            Nothing

        Err QrShare.RacerLink ->
            Nothing

        Err QrShare.PlayLink ->
            Nothing

        Err _ ->
            if isRoomCode trimmed then
                Just (Multiplayer.roomCodeFrom trimmed)

            else if isOwnLink trimmed then
                roomSegment |> Maybe.andThen linkCode

            else
                Nothing


{-| The hosts whose room links are this game's: the public site (`public/CNAME`,
the canonical link in `index.html`) and the local dev server (`make dev`,
README).
-}
ownHosts : List String
ownHosts =
    [ "ohoi.palikkaharrastajat.fi", "localhost" ]


{-| A link with no host (it starts with `#`), or one whose host, with or
without `http://` or `https://` and without its port, is in `ownHosts`. The
host is the text after the scheme up to the first `/`, `#` or `?`; a link with
`@` in it (a userinfo part, as in `ohoi...fi:1@other.host/`) is refused.
-}
isOwnLink : String -> Bool
isOwnLink trimmed =
    let
        lower =
            String.toLower trimmed

        withoutScheme =
            if String.startsWith "https://" lower then
                String.dropLeft 8 lower

            else if String.startsWith "http://" lower then
                String.dropLeft 7 lower

            else
                lower

        cutAt sep s =
            String.split sep s |> List.head |> Maybe.withDefault s

        authority =
            withoutScheme |> cutAt "/" |> cutAt "#" |> cutAt "?"

        host =
            cutAt ":" authority
    in
    String.startsWith "#" trimmed
        || (not (String.contains "@" authority) && List.member host ownHosts)
