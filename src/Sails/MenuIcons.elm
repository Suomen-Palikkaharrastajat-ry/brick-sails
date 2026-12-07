module Sails.MenuIcons exposing
    ( biome
    , difficulty
    , dynamicSplit
    , freeBuilding
    , musicOff
    , pvpShooting
    , ruleOfFourths
    , season
    , unsinkableHull
    , weather
    )

{-| Icons of the shipyard menu's world buttons, drawn in the Feather style
(24 × 24 view box, 2 px round strokes in the current colour) for the things
Feather has no icon for: the four biomes, spring, autumn, winter and
fog, and a gauge for how hostile the sea is. The rest come from
`FeatherIcons`.
-}

import FeatherIcons exposing (Icon)
import Game.MapParams exposing (Biome(..), Season(..), WeatherKind(..))
import Sails.Difficulty exposing (Difficulty(..))
import Svg exposing (Svg)
import Svg.Attributes as SA


{-| A barn for farmland, a spruce for the boreal forest, a mountain for the
fell and a cactus for the desert.
-}
biome : Biome -> Icon
biome kind =
    case kind of
        Farmland ->
            paths [ "M3 21h18", "M5 21V11l7-6 7 6v10", "M10 21v-5h4v5" ]

        Boreal ->
            paths [ "M12 2L6 10h3l-4 6h14l-4-6h3z", "M12 16v6" ]

        Fell ->
            paths [ "M2 20L9 7l4 6 3-4 6 11z", "M7.5 10l1.5 1 1.5-1" ]

        Desert ->
            paths [ "M10 21V5a2 2 0 0 1 4 0v16", "M10 13H8a2 2 0 0 1-2-2V8", "M14 11h2a2 2 0 0 0 2-2V7", "M5 21h14" ]


{-| A flower for spring, the sun for summer, a leaf for autumn and a
snowflake for winter.
-}
season : Season -> Icon
season kind =
    case kind of
        Spring ->
            FeatherIcons.customIcon
                [ Svg.circle [ SA.cx "12", SA.cy "8", SA.r "3" ] []
                , path "M12 11v11"
                , path "M12 18c-3 0-5-2-5-4 3 0 5 2 5 4z"
                ]

        Summer ->
            FeatherIcons.sun

        Autumn ->
            paths [ "M5 19C5 10 10 5 20 4c-1 10-6 15-15 15z", "M5 19l9-9" ]

        Winter ->
            paths [ "M12 2v20", "M3.3 7l17.4 10", "M3.3 17l17.4-10", "M9 4l3 2 3-2", "M9 20l3-2 3 2" ]


{-| The map's weather: Feather's sun and clouds, and three hazy lines for fog.
-}
weather : WeatherKind -> Icon
weather kind =
    case kind of
        Clear ->
            FeatherIcons.sun

        Overcast ->
            FeatherIcons.cloud

        Rain ->
            FeatherIcons.cloudRain

        Storm ->
            FeatherIcons.cloudLightning

        Fog ->
            paths [ "M7 6h10", "M4 10h16", "M3 14h18", "M6 18h12" ]

        Snow ->
            FeatherIcons.cloudSnow


{-| A gauge for how hostile the sea is (`Sails.Difficulty`): a half dial
with its needle far left for an empty sea, and one step further right for
each setting up to the full hostile fleet far right.
-}
difficulty : Difficulty -> Icon
difficulty setting =
    let
        needle =
            case setting of
                NoNpcs ->
                    "M12 17L6.8 14"

                FriendlyNpcs ->
                    "M12 17L10 11.4"

                FewHostile ->
                    "M12 17L14 11.4"

                Hostile ->
                    "M12 17L17.2 14"
    in
    FeatherIcons.customIcon
        [ path "M3 17a9 9 0 0 1 18 0"
        , path "M3 21h18"
        , path needle
        , Svg.circle [ SA.cx "12", SA.cy "17", SA.r "1", SA.fill "currentColor" ] []
        ]


{-| Viewport frame with vertical rule-of-fourths guides and a subject marker
on the first-fourth line for the dynamic framing toggle.
-}
ruleOfFourths : Icon
ruleOfFourths =
    FeatherIcons.customIcon
        [ Svg.rect [ SA.x "2", SA.y "5", SA.width "20", SA.height "14", SA.rx "2" ] []
        , path "M7 5v14"
        , path "M12 5v14"
        , path "M17 5v14"
        , Svg.circle [ SA.cx "7", SA.cy "12", SA.r "1.75", SA.fill "currentColor" ] []
        ]


{-| Crossed swords icon for toggling player-vs-player (P2P) cannon fire.
-}
pvpShooting : Icon
pvpShooting =
    FeatherIcons.customIcon
        [ path "M14.5 17.5L3 6V3h3l11.5 11.5"
        , path "M13 19l6-6"
        , path "M16 16l4 4"
        , path "M19 21l2-2"
        , path "M14.5 6.5L18 3h3v3l-3.5 3.5"
        , path "M5 14l4 4"
        , path "M7 17l-3 3"
        , path "M3 19l2 2"
        ]


{-| Split viewport frame with center divider and opposing arrows for
toggling dynamic vs. always-split hot-seat viewports.
-}
dynamicSplit : Icon
dynamicSplit =
    FeatherIcons.customIcon
        [ Svg.rect [ SA.x "2", SA.y "5", SA.width "20", SA.height "14", SA.rx "2" ] []
        , path "M12 5v14"
        , path "M9 10l-2 2 2 2"
        , path "M15 10l2 2-2 2"
        ]


{-| Shield with checkmark icon for toggling Unsinkable Hull (kid / explorer
mode).
-}
unsinkableHull : Icon
unsinkableHull =
    FeatherIcons.customIcon
        [ path "M12 22s8-4 8-10V5l-8-3-8 3v7c0 6 8 10 8 10z"
        , path "M9 12l2 2 4-4"
        ]


{-| Studded LEGO brick with a plus sparkle for toggling Free Island Building
(unlimited coin budget).
-}
freeBuilding : Icon
freeBuilding =
    FeatherIcons.customIcon
        [ Svg.rect [ SA.x "3", SA.y "11", SA.width "18", SA.height "9", SA.rx "1.5" ] []
        , path "M7 11V8.5h4V11"
        , path "M13 11V8.5h4V11"
        , path "M12 2v4"
        , path "M10 4h4"
        ]


{-| Feather's music note with a diagonal slash, matching `FeatherIcons.volumeX`
when sea shanty music is muted.
-}
musicOff : Icon
musicOff =
    FeatherIcons.customIcon
        [ path "M9 18V5l12-2v13"
        , Svg.circle [ SA.cx "6", SA.cy "18", SA.r "3" ] []
        , Svg.circle [ SA.cx "18", SA.cy "16", SA.r "3" ] []
        , Svg.line [ SA.x1 "2", SA.y1 "2", SA.x2 "22", SA.y2 "22" ] []
        ]


paths : List String -> Icon
paths ds =
    FeatherIcons.customIcon (List.map path ds)


path : String -> Svg Never
path d =
    Svg.path [ SA.d d ] []
