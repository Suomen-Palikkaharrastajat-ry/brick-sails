module Sails.Quality exposing
    ( FrameMonitor
    , QualityMode
    , Settings
    , antialiasEnabled
    , fromString
    , initMonitor
    , initialTier
    , isAdaptive
    , modeFromString
    , modeToString
    , nextMode
    , recordFrame
    , resolveTier
    , settings
    , stepDown
    , toString
    )

{-| Three-tier adaptive graphics quality (`High`, `Balanced`, `Low`) for Brick
Sails.

Wraps the shared `Game.Quality` tier state and `FrameMonitor`, adding Sails'
per-tier ocean, prop, stud, and wake distance budgets consumed by
`OceanShader`, `Render`, and `Sail`.

-}

import Game.Quality as Shared exposing (QualityTier(..))


{-| Re-exported player-selectable graphics quality preference (`Auto` or `Fixed`).
-}
type alias QualityMode =
    Shared.QualityMode


{-| Per-tier rendering budgets consumed by `OceanShader`, `Render`, and `Sail`.
-}
type alias Settings =
    { tier : QualityTier
    , renderScaleCeiling : Float
    , fogNearScale : Float
    , fogNearGloom : Float
    , fogFarScale : Float
    , fogFarGloom : Float
    , waterGrid : Int
    , snapWater : Bool
    , shaderQuality : Float
    , studRange : Float
    , nearDressingDist : Float
    , smallPropDist : Float
    , wakeDist : Float
    , edgeShader : Bool
    }


{-| Serialise a quality tier for ports and `localStorage`.
-}
toString : QualityTier -> String
toString =
    Shared.toString


{-| Parse a quality tier from JS boot flags or `localStorage`.
-}
fromString : String -> Maybe QualityTier
fromString =
    Shared.fromString


{-| Step down one tier when the device is under frame-time or memory pressure.
-}
stepDown : QualityTier -> QualityTier
stepDown =
    Shared.stepDown


{-| Serialise a quality mode for ports and `localStorage`.
-}
modeToString : Shared.QualityMode -> String
modeToString =
    Shared.modeToString


{-| Parse a quality mode from JS boot flags or `localStorage`.
-}
modeFromString : String -> Maybe Shared.QualityMode
modeFromString =
    Shared.modeFromString


{-| Cycle through quality modes in settings: `Auto -> High -> Balanced -> Low -> Auto`.
-}
nextMode : Shared.QualityMode -> Shared.QualityMode
nextMode =
    Shared.nextMode


{-| True when adaptive scaling and proactive step-downs are active.
-}
isAdaptive : Shared.QualityMode -> Bool
isAdaptive =
    Shared.isAdaptive


{-| Resolve active tier from crash safe-mode, player mode, mobile viewport, and detected tier.
-}
resolveTier :
    { safeMode : Bool
    , isMobile : Bool
    , mode : Shared.QualityMode
    , autoTier : Maybe QualityTier
    }
    -> QualityTier
resolveTier =
    Shared.resolveTier


{-| Whether WebGL antialiasing (MSAA) should be requested for the tier and render scale.
-}
antialiasEnabled : QualityTier -> Float -> Bool
antialiasEnabled =
    Shared.antialiasEnabled


{-| Choose the starting quality tier from crash safe-mode, mobile viewport,
and any saved/detected tier from JS.
-}
initialTier : { safeMode : Bool, isMobile : Bool, detected : Maybe QualityTier } -> QualityTier
initialTier =
    Shared.initialTier


{-| Concrete rendering and distance budgets for a quality tier.
-}
settings : QualityTier -> Settings
settings tier =
    case tier of
        Shared.High ->
            { tier = Shared.High
            , renderScaleCeiling = Shared.renderScaleCeiling Shared.High
            , fogNearScale = 90
            , fogNearGloom = 45
            , fogFarScale = 340
            , fogFarGloom = 150
            , waterGrid = 64
            , snapWater = False
            , shaderQuality = 0.0
            , studRange = 55
            , nearDressingDist = 120
            , smallPropDist = 90
            , wakeDist = 100
            , edgeShader = True
            }

        Shared.Balanced ->
            { tier = Shared.Balanced
            , renderScaleCeiling = Shared.renderScaleCeiling Shared.Balanced
            , fogNearScale = 60
            , fogNearGloom = 30
            , fogFarScale = 220
            , fogFarGloom = 100
            , waterGrid = 36
            , snapWater = True
            , shaderQuality = 1.0
            , studRange = 0
            , nearDressingDist = 75
            , smallPropDist = 45
            , wakeDist = 45
            , edgeShader = False
            }

        Shared.Low ->
            { tier = Shared.Low
            , renderScaleCeiling = Shared.renderScaleCeiling Shared.Low
            , fogNearScale = 45
            , fogNearGloom = 20
            , fogFarScale = 170
            , fogFarGloom = 80
            , waterGrid = 24
            , snapWater = True
            , shaderQuality = 2.0
            , studRange = 0
            , nearDressingDist = 55
            , smallPropDist = 30
            , wakeDist = 20
            , edgeShader = False
            }


{-| Runtime frame-pressure monitor that counts frame hitches (`dtMs > 80`)
and sustained low render scale (`scale <= 0.70`) to trigger a proactive tier
step-down.
-}
type alias FrameMonitor =
    Shared.FrameMonitor


{-| Fresh frame monitor state.
-}
initMonitor : FrameMonitor
initMonitor =
    Shared.initMonitor


{-| Record one animation frame (`dtMs`, current `renderScale`) and report
whether quality should proactively step down one tier.
-}
recordFrame : Float -> Float -> FrameMonitor -> ( FrameMonitor, Bool )
recordFrame =
    Shared.recordFrame
