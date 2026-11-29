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
  - `waypointIndex`: the next waypoint to reach
    (`CourseProgress.currentWaypointIndex`).
  - `elapsedSeconds`: the time the run has taken so far
    (`CourseProgress.elapsedSeconds`).
  - `splits`: the times of the checkpoints reached (`CourseProgress.splits`).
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
    , waypointIndex : Int
    , elapsedSeconds : Float
    , splits : List Float
    , treasureFound : List Int
    , shipsSunk : Int
    , coins : Int
    , difficulty : Difficulty
    }


{-| The schema version written by `encode` and required by `decoder`.
-}
version : Int
version =
    1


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
        , ( "waypointIndex", Encode.int snapshot.waypointIndex )
        , ( "elapsedSeconds", Encode.float snapshot.elapsedSeconds )
        , ( "splits", Encode.list Encode.float snapshot.splits )
        , ( "treasureFound", Encode.list Encode.int snapshot.treasureFound )
        , ( "shipsSunk", Encode.int snapshot.shipsSunk )
        , ( "coins", Encode.int snapshot.coins )
        , ( "difficulty", Encode.string (Difficulty.toString snapshot.difficulty) )
        ]


{-| Decode a snapshot. It fails on a missing or mistyped field, on an unknown
difficulty, and on a `version` other than the current one.
-}
decoder : Decoder VoyageSnapshot
decoder =
    Decode.field "version" Decode.int
        |> Decode.andThen
            (\found ->
                if found == version then
                    bodyDecoder

                else
                    Decode.fail ("unsupported voyage snapshot version " ++ String.fromInt found)
            )


bodyDecoder : Decoder VoyageSnapshot
bodyDecoder =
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
        |> required "waypointIndex" Decode.int
        |> required "elapsedSeconds" Decode.float
        |> required "splits" (Decode.list Decode.float)
        |> required "treasureFound" (Decode.list Decode.int)
        |> required "shipsSunk" Decode.int
        |> required "coins" Decode.int
        |> required "difficulty" difficultyDecoder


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
