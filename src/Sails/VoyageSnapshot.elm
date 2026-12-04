module Sails.VoyageSnapshot exposing
    ( VoyageSnapshot
    , decoder
    , encode
    , fromJsonString
    , toJsonString
    , version
    )

{-| A small snapshot of a sailing voyage, so that a browser crash can resume
the run where it was instead of starting over.

It holds only what is needed to carry on: where the boat is and how it moves,
its hull health, its sail level and whether it is anchored, the course it
sails and how far the run has got on it, the time on the clock, and the
difficulty of the sea. Everything derived from these (meshes, particles,
debris, pirates, the sea state, the camera) and everything shared with a
multiplayer room is left out: it is rebuilt when the voyage is restored.

The JSON carries a schema `version`. A snapshot with another version, or text
that does not decode, reads back as `Nothing`.

-}

import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Sails.Difficulty as Difficulty exposing (Difficulty)
import Sails.Trading as Trading


{-| The saved state of a voyage.

  - `courseId`: the id of the course being sailed (the `id` of `Sails.Types.Course`),
    so the same map is rebuilt on restore.
  - `simTime`: the simulation clock, in seconds.
  - `x`, `y`, `z`: the boat's position (`SailingState.position`). Stored as
    plain floats because `Math.Vector3.Vec3` is opaque.
  - `heading`: the boat's heading, in degrees.
  - `speed`: the boat's speed, in m/s.
  - `hullHealth`: the hull health (`health` of `Sails.Hull.Hull`).
  - `sailLevel`: the sail level (the sail level of `Sails.Physics`).
  - `anchored`: whether the boat is anchored.
  - `harboursVisited`: the indices of the harbours docked at
    (`CourseProgress.harboursVisited`).
  - `elapsedSeconds`: the time the run has taken so far
    (`CourseProgress.elapsedSeconds`).
  - `treasureFound`: the ids of the treasure collected
    (`CourseProgress.treasureFound`).
  - `shipsSunk`: how many patrol ships have been sunk
    (`CourseProgress.shipsSunk`).
  - `coins`: the gold coins earned so far (`CourseProgress.coins`).
  - `difficulty`: how hostile the sea is (`Sails.Difficulty`).

-}
type alias VoyageSnapshot =
    { courseId : String
    , simTime : Float
    , x : Float
    , y : Float
    , z : Float
    , heading : Float
    , speed : Float
    , hullHealth : Float
    , sailLevel : Int
    , anchored : Bool
    , harboursVisited : List Int
    , elapsedSeconds : Float
    , treasureFound : List Int
    , shipsSunk : Int
    , coins : Int
    , difficulty : Difficulty
    , builtPlots : List { plotId : String, ldraw : String }
    , trading : Trading.TradingState
    }


{-| The schema version written by `encode` and required by `decoder`.
-}
version : Int
version =
    3


{-| Encode a snapshot as a JSON value, with the current `version` first.
-}
encode : VoyageSnapshot -> Encode.Value
encode snapshot =
    Encode.object
        [ ( "version", Encode.int version )
        , ( "courseId", Encode.string snapshot.courseId )
        , ( "simTime", Encode.float snapshot.simTime )
        , ( "position"
          , Encode.object
                [ ( "x", Encode.float snapshot.x )
                , ( "y", Encode.float snapshot.y )
                , ( "z", Encode.float snapshot.z )
                ]
          )
        , ( "heading", Encode.float snapshot.heading )
        , ( "speed", Encode.float snapshot.speed )
        , ( "hullHealth", Encode.float snapshot.hullHealth )
        , ( "sailLevel", Encode.int snapshot.sailLevel )
        , ( "anchored", Encode.bool snapshot.anchored )
        , ( "harboursVisited", Encode.list Encode.int snapshot.harboursVisited )
        , ( "elapsedSeconds", Encode.float snapshot.elapsedSeconds )
        , ( "treasureFound", Encode.list Encode.int snapshot.treasureFound )
        , ( "shipsSunk", Encode.int snapshot.shipsSunk )
        , ( "coins", Encode.int snapshot.coins )
        , ( "difficulty", Encode.string (Difficulty.toString snapshot.difficulty) )
        , ( "builtPlots", Encode.list encodeBuiltPlot snapshot.builtPlots )
        , ( "trading", encodeTrading snapshot.trading )
        ]


{-| Decode a snapshot. It fails on a missing or mistyped field, on an unknown
difficulty, and on a `version` other than 2 or 3.
-}
decoder : Decoder VoyageSnapshot
decoder =
    Decode.field "version" Decode.int
        |> Decode.andThen
            (\found ->
                if found == version then
                    bodyDecoderV3

                else if found == 2 then
                    bodyDecoderV2

                else
                    Decode.fail ("unsupported voyage snapshot version " ++ String.fromInt found)
            )


bodyDecoderV2 : Decoder VoyageSnapshot
bodyDecoderV2 =
    bodyDecoderBase
        |> custom (Decode.succeed [])
        |> custom (Decode.succeed Trading.empty)


bodyDecoderV3 : Decoder VoyageSnapshot
bodyDecoderV3 =
    bodyDecoderBase
        |> required "builtPlots" (Decode.list builtPlotDecoder)
        |> required "trading" tradingDecoder


bodyDecoderBase : Decoder (List { plotId : String, ldraw : String } -> Trading.TradingState -> VoyageSnapshot)
bodyDecoderBase =
    Decode.succeed VoyageSnapshot
        |> required "courseId" Decode.string
        |> required "simTime" Decode.float
        |> custom (Decode.at [ "position", "x" ] Decode.float)
        |> custom (Decode.at [ "position", "y" ] Decode.float)
        |> custom (Decode.at [ "position", "z" ] Decode.float)
        |> required "heading" Decode.float
        |> required "speed" Decode.float
        |> required "hullHealth" Decode.float
        |> required "sailLevel" Decode.int
        |> required "anchored" Decode.bool
        |> required "harboursVisited" (Decode.list Decode.int)
        |> required "elapsedSeconds" Decode.float
        |> required "treasureFound" (Decode.list Decode.int)
        |> required "shipsSunk" Decode.int
        |> required "coins" Decode.int
        |> required "difficulty" difficultyDecoder


encodeBuiltPlot : { plotId : String, ldraw : String } -> Encode.Value
encodeBuiltPlot plot =
    Encode.object
        [ ( "plotId", Encode.string plot.plotId )
        , ( "ldraw", Encode.string plot.ldraw )
        ]


builtPlotDecoder : Decoder { plotId : String, ldraw : String }
builtPlotDecoder =
    Decode.map2 (\plotId ldraw -> { plotId = plotId, ldraw = ldraw })
        (Decode.field "plotId" Decode.string)
        (Decode.field "ldraw" Decode.string)


encodeTrading : Trading.TradingState -> Encode.Value
encodeTrading trading =
    Encode.object
        [ ( "cargo", encodeCargo trading.cargo )
        , ( "lots", Encode.list encodeLot trading.lots )
        ]


{-| The hold. Saves from before the lots were kept have no `lots`: their
units sell at the full price.
-}
tradingDecoder : Decoder Trading.TradingState
tradingDecoder =
    Decode.map2 Trading.TradingState
        (Decode.field "cargo" cargoDecoder)
        (Decode.oneOf [ Decode.field "lots" (Decode.list lotDecoder), Decode.succeed [] ])


encodeLot : Trading.Lot -> Encode.Value
encodeLot lot =
    Encode.object
        [ ( "good", Encode.string (Trading.goodId lot.good) )
        , ( "harbour", Encode.int lot.harbour )
        ]


lotDecoder : Decoder Trading.Lot
lotDecoder =
    Decode.map2 (\good harbour -> { good = good, harbour = harbour })
        (Decode.field "good" goodDecoder)
        (Decode.field "harbour" Decode.int)


goodDecoder : Decoder Trading.Good
goodDecoder =
    Decode.string
        |> Decode.andThen
            (\id ->
                case Trading.goodFromId id of
                    Just good ->
                        Decode.succeed good

                    Nothing ->
                        Decode.fail ("unknown trade good " ++ id)
            )


encodeCargo : Trading.Cargo -> Encode.Value
encodeCargo cargo =
    Encode.object
        [ ( "timber", Encode.int cargo.timber )
        , ( "spice", Encode.int cargo.spice )
        , ( "fish", Encode.int cargo.fish )
        , ( "stone", Encode.int cargo.stone )
        ]


cargoDecoder : Decoder Trading.Cargo
cargoDecoder =
    Decode.map4 Trading.Cargo
        (Decode.field "timber" Decode.int)
        (Decode.field "spice" Decode.int)
        (Decode.field "fish" Decode.int)
        (Decode.field "stone" Decode.int)


{-| Decode one field and feed it to the decoder built so far.
-}
required : String -> Decoder a -> Decoder (a -> b) -> Decoder b
required name fieldDecoder =
    custom (Decode.field name fieldDecoder)


{-| Decode a value and feed it to the decoder built so far.
-}
custom : Decoder a -> Decoder (a -> b) -> Decoder b
custom valueDecoder partial =
    Decode.map2 (|>) valueDecoder partial


{-| A saved difficulty, read back with `Sails.Difficulty.fromString`.
-}
difficultyDecoder : Decoder Difficulty
difficultyDecoder =
    Decode.string
        |> Decode.andThen
            (\text ->
                case Difficulty.fromString text of
                    Just difficulty ->
                        Decode.succeed difficulty

                    Nothing ->
                        Decode.fail ("unknown difficulty " ++ text)
            )


{-| Read a snapshot from JSON text. Nothing for text that is not JSON, that
does not match the snapshot, or that has another `version`.
-}
fromJsonString : String -> Maybe VoyageSnapshot
fromJsonString text =
    Decode.decodeString decoder text
        |> Result.toMaybe


{-| Write a snapshot as compact JSON text, the form `fromJsonString` reads.
-}
toJsonString : VoyageSnapshot -> String
toJsonString snapshot =
    Encode.encode 0 (encode snapshot)
