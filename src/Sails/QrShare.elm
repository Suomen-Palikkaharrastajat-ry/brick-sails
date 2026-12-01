module Sails.QrShare exposing
    ( QrCode(..)
    , ScanRejection(..)
    , defaultShareBase
    , maxQrLength
    , parseScanned
    , qrCode
    , scanConfig
    , shareUrl
    )

{-| Showing and scanning build QR codes (`Game.QrShare`) for Brick Sails:
encodes a ship build link up to `maxQrLength` and validates scanned QR codes,
turning away Brick Racer links (`RacerLink`), Brick Play links (`PlayLink`),
room invitations (`RoomLink`), and non-build text (`NotABuildLink`).
-}

import Game.QrShare as Shared
import QRCode


{-| The longest link drawn as a QR code: 1273 characters (version 25 Low).
-}
maxQrLength : Int
maxQrLength =
    Shared.maxQrLength


{-| The page the link opens when the app does not know its own address.
-}
defaultShareBase : String
defaultShareBase =
    "https://ohoi.palikkaharrastajat.fi/"


{-| Configuration for filtering scanned QR codes for Brick Sails.
-}
scanConfig : Shared.ScanConfig
scanConfig =
    { otherGameHosts = [ ( "pienajot.", "racer" ) ] }


{-| The QR code of a link, or why there is none: the link is longer than
`maxQrLength` (its length is given), or the encoder refused it.
-}
type QrCode
    = QrReady QRCode.QRCode
    | TooLong Int


{-| Why a scanned code is not opened as a ship build.
-}
type ScanRejection
    = RacerLink
    | PlayLink
    | RoomLink
    | NotABuildLink


{-| The page link of a build hash (`#b/...`) on `base`. An empty base drops its
hash and defaults to `defaultShareBase`.
-}
shareUrl : String -> String -> String
shareUrl =
    Shared.shareUrl defaultShareBase


{-| The QR code of `link`, unless it is too long to scan.
-}
qrCode : String -> QrCode
qrCode link =
    case Shared.qrCode link of
        Shared.QrReady code ->
            QrReady code

        Shared.TooLong length ->
            TooLong length


{-| The build hash in a scanned code, `#b/...` or `#model=...` (without any
`map=` part), or why there is none.
-}
parseScanned : String -> Result ScanRejection String
parseScanned raw =
    case Shared.parseScanned scanConfig raw of
        Ok hash ->
            Ok hash

        Err (Shared.OtherGameLink _) ->
            Err RacerLink

        Err Shared.PlayLink ->
            Err PlayLink

        Err Shared.RoomLink ->
            Err RoomLink

        Err Shared.NotABuildLink ->
            Err NotABuildLink
