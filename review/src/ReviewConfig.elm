module ReviewConfig exposing (config)

{-| elm-review configuration of the Brick Frame games (brick-racer, brick-sails).
-}

import LlmAgent.NoExposingEverything
import LlmAgent.NoTailwindRawStrings
import LlmAgent.RequireModuleDoc
import LlmAgent.RequireTypeAnnotation
import Review.Rule as Rule exposing (Rule)


generatedDirectories : List String
generatedDirectories =
    [ ".elm-tailwind/"

    -- brick-studio's own simulator tests: only for `LDraw.CuratedParts` (the
    -- visible curated parts) in the palette tests; reviewed in brick-studio
    , "vendor/packages/brick-frame-simulator/tests/"
    ]


generatedFiles : List String
generatedFiles =
    [ "vendor/packages/brick-frame-data/src/Data.elm"
    , "vendor/packages/brick-frame-simulator/src/LDraw/ColorData.elm"
    ]


config : List Rule
config =
    [ LlmAgent.NoTailwindRawStrings.rule
    , LlmAgent.RequireModuleDoc.rule
    , LlmAgent.RequireTypeAnnotation.rule
    , LlmAgent.NoExposingEverything.rule
    ]
        |> List.map (Rule.ignoreErrorsForDirectories generatedDirectories)
        |> List.map (Rule.ignoreErrorsForFiles generatedFiles)
