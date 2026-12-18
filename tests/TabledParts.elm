module TabledParts exposing (hiddenPaletteParts, notVisible, staleHiddenPaletteParts, untabled)

{-| Which parts the game's built-in models and palettes may use.

Every part of a built-in build (starter hulls, boats, NPC ships, scenery,
the builder harbour, island templates and island props) must have an entry in
the connection table (`LDraw.Connectivity.knownCatalogPart`, moved names
followed), so `Studio.Health`, the drop placement and the connection checks
judge it instead of skipping it. That includes the plant decor (2417 leaves,
3470/3471 trees), tabled since the connectivity review: the tilted palm
fronds and the stacked tree crowns are checked like any other part.

Every palette part must be a visible curated part (`LDraw.CuratedParts`,
generated from brick-catalog's `curated-parts.json`), except
`hiddenPaletteParts`.

-}

import Dict exposing (Dict)
import LDraw.Connectivity as Connectivity
import LDraw.CuratedParts as CuratedParts
import LDraw.Document as Document exposing (Document)
import Set exposing (Set)


{-| Palette parts allowed although brick-catalog hides them, with the reason.
-}
hiddenPaletteParts : Dict String String
hiddenPaletteParts =
    Dict.fromList
        [ ( "60601.dat", "Glass for Window 1 x 2 x 2 without Sill: plot dock and island houses; hidden in brick-catalog; to be unhidden there (connectivity review D3)" )
        , ( "60602.dat", "Glass for Window 1 x 2 x 3: plot dock and island houses; hidden in brick-catalog; to be unhidden there (connectivity review D3)" )
        ]


{-| The parts of `doc` (flattened, submodels expanded) without a
connection-table entry, each once.
-}
untabled : Document -> List String
untabled doc =
    Document.flattenedPlacements doc
        |> List.map .part
        |> List.filter (\p -> Connectivity.knownCatalogPart p == Nothing)
        |> Set.fromList
        |> Set.toList


{-| The files that are not visible curated parts and not `hiddenPaletteParts`.
-}
notVisible : List String -> List String
notVisible files =
    List.filter (\f -> not (Set.member (String.toLower f) visible) && not (Dict.member (String.toLower f) hiddenPaletteParts)) files


{-| The `hiddenPaletteParts` that a palette (`files`) no longer uses or that
the catalog shows again: drop them from the list.
-}
staleHiddenPaletteParts : List String -> List String
staleHiddenPaletteParts files =
    hiddenPaletteParts
        |> Dict.keys
        |> List.filter (\f -> not (List.member f (List.map String.toLower files)) || Set.member f visible)


visible : Set String
visible =
    Set.fromList CuratedParts.visibleFiles
