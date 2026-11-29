module Sails.SavedGame exposing (SavedGame, fromJsonString, toJsonString)

{-| A voyage saved when the player leaves it at anchor ("Save game"): the
course's map (its hash, `Sails.Ingest.encodeMapHash`) and the voyage as a
`Sails.VoyageSnapshot`. The boat is not part of it, so a saved game resumes
with the player's current build.
-}

import Json.Decode as Decode
import Json.Encode as Encode
import Sails.VoyageSnapshot as VoyageSnapshot exposing (VoyageSnapshot)


type alias SavedGame =
    { mapHash : String
    , snapshot : VoyageSnapshot
    }


toJsonString : SavedGame -> String
toJsonString saved =
    Encode.encode 0
        (Encode.object
            [ ( "mapHash", Encode.string saved.mapHash )
            , ( "snapshot", Encode.string (VoyageSnapshot.toJsonString saved.snapshot) )
            ]
        )


{-| The saved game in its JSON text, or Nothing when the text is not one.
-}
fromJsonString : String -> Maybe SavedGame
fromJsonString text =
    Decode.decodeString
        (Decode.map2 Tuple.pair
            (Decode.field "mapHash" Decode.string)
            (Decode.field "snapshot" Decode.string)
        )
        text
        |> Result.toMaybe
        |> Maybe.andThen
            (\( mapHash, raw ) ->
                VoyageSnapshot.fromJsonString raw
                    |> Maybe.map (\snapshot -> { mapHash = mapHash, snapshot = snapshot })
            )
