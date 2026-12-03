module Sails.Quality exposing
    ( FrameMonitor
    , QualityTier(..)
    , Settings
    , fromString
    , initMonitor
    , initialTier
    , recordFrame
    , settings
    , stepDown
    , toString
    )

{-| Three-tier adaptive graphics quality (`High`, `Balanced`, `Low`) for Brick
Sails.

High-end desktops run at full detail (`High`). Mobile devices and mid-range
hardware start at `Balanced`, while low-memory devices or post-crash restarts
start at `Low`. During a voyage, `FrameMonitor` watches for sustained slow
canvas scaling or repeated frame hitches (`dtMs > 80 ms`) and proactively steps
quality down one tier at a time.

-}


{-| Rendering and resource quality tier.
-}
type QualityTier
    = High
    | Balanced
    | Low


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
toString tier =
    case tier of
        High ->
            "high"

        Balanced ->
            "balanced"

        Low ->
            "low"


{-| Parse a quality tier from JS boot flags or `localStorage`.
-}
fromString : String -> Maybe QualityTier
fromString raw =
    case String.toLower (String.trim raw) of
        "high" ->
            Just High

        "balanced" ->
            Just Balanced

        "low" ->
            Just Low

        _ ->
            Nothing


{-| Step down one tier when the device is under frame-time or memory pressure.
-}
stepDown : QualityTier -> QualityTier
stepDown tier =
    case tier of
        High ->
            Balanced

        Balanced ->
            Low

        Low ->
            Low


{-| Choose the starting quality tier from crash safe-mode, mobile viewport,
and any saved/detected tier from JS.
-}
initialTier : { safeMode : Bool, isMobile : Bool, detected : Maybe QualityTier } -> QualityTier
initialTier opts =
    if opts.safeMode then
        Low

    else
        case opts.detected of
            Just tier ->
                if opts.isMobile && tier == High then
                    Balanced

                else
                    tier

            Nothing ->
                if opts.isMobile then
                    Balanced

                else
                    High


{-| Concrete rendering and distance budgets for a quality tier.
-}
settings : QualityTier -> Settings
settings tier =
    case tier of
        High ->
            { tier = High
            , renderScaleCeiling = 1.0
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

        Balanced ->
            { tier = Balanced
            , renderScaleCeiling = 0.75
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

        Low ->
            { tier = Low
            , renderScaleCeiling = 0.7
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
    { hitches : Int
    , lowScaleSeconds : Float
    , cooldownSeconds : Float
    }


{-| Fresh frame monitor state.
-}
initMonitor : FrameMonitor
initMonitor =
    { hitches = 0
    , lowScaleSeconds = 0
    , cooldownSeconds = 0
    }


hitchThresholdMs : Float
hitchThresholdMs =
    80


maxTrackedFrameMs : Float
maxTrackedFrameMs =
    250


hitchCountLimit : Int
hitchCountLimit =
    5


lowScaleThreshold : Float
lowScaleThreshold =
    0.7


lowScaleWindowSeconds : Float
lowScaleWindowSeconds =
    4.0


stepDownCooldownSeconds : Float
stepDownCooldownSeconds =
    8.0


{-| Record one animation frame (`dtMs`, current `renderScale`) and report
whether quality should proactively step down one tier.
-}
recordFrame : Float -> Float -> FrameMonitor -> ( FrameMonitor, Bool )
recordFrame dtMs renderScale monitor =
    if dtMs <= 0 || dtMs > maxTrackedFrameMs then
        ( monitor, False )

    else
        let
            dtSec : Float
            dtSec =
                dtMs / 1000
        in
        if monitor.cooldownSeconds > 0 then
            ( { monitor | cooldownSeconds = max 0 (monitor.cooldownSeconds - dtSec) }, False )

        else
            let
                nextHitches : Int
                nextHitches =
                    if dtMs > hitchThresholdMs then
                        monitor.hitches + 1

                    else
                        monitor.hitches

                nextLowScale : Float
                nextLowScale =
                    if renderScale <= lowScaleThreshold then
                        monitor.lowScaleSeconds + dtSec

                    else
                        max 0 (monitor.lowScaleSeconds - dtSec * 0.5)
            in
            if nextHitches >= hitchCountLimit || nextLowScale >= lowScaleWindowSeconds then
                ( { hitches = 0
                  , lowScaleSeconds = 0
                  , cooldownSeconds = stepDownCooldownSeconds
                  }
                , True
                )

            else
                ( { monitor
                    | hitches = nextHitches
                    , lowScaleSeconds = nextLowScale
                  }
                , False
                )
