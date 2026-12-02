module Sails.Chart exposing
    ( Bounds
    , Chart
    , IslandShape
    , PierTick
    , fromArchipelago
    , fromMap
    , view
    )

{-| Top-down nautical chart preview of a generated archipelago (`Sails.Chart`)
for the shipyard's world picker (`Pages.Shipyard`).

`fromMap` generates the archipelago via `Sails.Archipelago.generate` and extracts
each island's brick-stepped silhouette (`Sails.IslandTemplates.gridFor` merged
with `Sails.IslandGrid.mergeRects`), harbour pier ticks (`IslandGrid.pierPlacement`),
sailing legs (`Archipelago.legs`), treasure-isle positions, and wind direction.
`view` draws them as a uniform-aspect SVG chart coloured with the map's
`Sails.World.islandPalette` LDraw colours.

-}

import DesignTokens.Colors as Brand
import Game.BrickLook as BrickLook
import Game.MapParams exposing (MapParams)
import Html exposing (Html)
import Html.Attributes as Attr
import Math.Vector3 as Vec3 exposing (Vec3)
import Sails.Archipelago as Archipelago exposing (Archipelago)
import Sails.IslandGrid as IslandGrid exposing (Rect, Tier(..))
import Sails.IslandTemplates as IslandTemplates
import Sails.Types exposing (Island, IslandRole(..))
import Sails.World as World exposing (IslandPalette)
import Svg exposing (Svg)
import Svg.Attributes as SvgA


{-| World-space bounding box of the charted archipelago, in metres.
-}
type alias Bounds =
    { minX : Float
    , maxX : Float
    , minZ : Float
    , maxZ : Float
    }


{-| A short line segment representing a harbour pier extending from an island's
shore in world coordinates.
-}
type alias PierTick =
    { x0 : Float
    , z0 : Float
    , x1 : Float
    , z1 : Float
    }


{-| Pre-merged brick silhouette and pier ticks for one island on the chart.
-}
type alias IslandShape =
    { island : Island
    , span : Float
    , gridWidth : Int
    , gridDepth : Int
    , rects : List Rect
    , piers : List PierTick
    }


{-| Everything needed to draw the nautical chart of an archipelago.
-}
type alias Chart =
    { archipelago : Archipelago
    , islands : List IslandShape
    , routePoints : List ( Float, Float )
    , bounds : Bounds
    }


{-| Build a nautical chart directly from `MapParams`.
-}
fromMap : MapParams -> Chart
fromMap map =
    fromArchipelago (Archipelago.generate map)


{-| Build a nautical chart from an already-generated `Archipelago`.
-}
fromArchipelago : Archipelago -> Chart
fromArchipelago arch =
    let
        firstRoute =
            List.head arch.routes

        routePoints =
            firstRoute
                |> Maybe.map (Archipelago.routePoints arch)
                |> Maybe.withDefault []

        harbourBearings =
            firstRoute
                |> Maybe.map .harbours
                |> Maybe.withDefault []

        finalBearing =
            firstRoute
                |> Maybe.map .finalBearing
                |> Maybe.withDefault 0

        bearingsFor isl =
            let
                harbourHits =
                    harbourBearings
                        |> List.filterMap
                            (\( hIsl, b ) ->
                                if hIsl == isl then
                                    Just b

                                else
                                    Nothing
                            )
            in
            if isl == arch.hub then
                finalBearing :: harbourHits

            else
                harbourHits

        shapeOf isl =
            let
                templateGrid =
                    IslandTemplates.gridFor isl

                rw =
                    IslandGrid.rotatedWidth templateGrid

                rd =
                    IslandGrid.rotatedDepth templateGrid

                span =
                    templateGrid.worldSpan * isl.radius

                toTick b =
                    let
                        placement =
                            IslandGrid.pierPlacement isl templateGrid b

                        dx =
                            sin (degrees placement.bearing)

                        dz =
                            cos (degrees placement.bearing)
                    in
                    { x0 = placement.shoreX
                    , z0 = placement.shoreZ
                    , x1 = placement.shoreX + 4.5 * dx
                    , z1 = placement.shoreZ + 4.5 * dz
                    }
            in
            { island = isl
            , span = span
            , gridWidth = rw
            , gridDepth = rd
            , rects = IslandGrid.mergeRects templateGrid
            , piers = List.map toTick (bearingsFor isl)
            }

        islands =
            List.map shapeOf arch.islands

        xs =
            List.concatMap (\isl -> [ isl.x - isl.radius, isl.x + isl.radius ]) arch.islands
                ++ List.map Tuple.first routePoints

        zs =
            List.concatMap (\isl -> [ isl.z - isl.radius, isl.z + isl.radius ]) arch.islands
                ++ List.map Tuple.second routePoints

        margin =
            10

        minX =
            (List.minimum xs |> Maybe.withDefault -60) - margin

        maxX =
            (List.maximum xs |> Maybe.withDefault 60) + margin

        minZ =
            (List.minimum zs |> Maybe.withDefault -60) - margin

        maxZ =
            (List.maximum zs |> Maybe.withDefault 60) + margin
    in
    { archipelago = arch
    , islands = islands
    , routePoints = routePoints
    , bounds =
        { minX = minX
        , maxX = maxX
        , minZ = minZ
        , maxZ = maxZ
        }
    }


{-| Draw the nautical chart as a responsive uniform-aspect SVG. `label` is the
accessible name of the image.
-}
view : String -> Chart -> Html msg
view label chart =
    let
        spanX =
            max 1 (chart.bounds.maxX - chart.bounds.minX)

        spanZ =
            max 1 (chart.bounds.maxZ - chart.bounds.minZ)

        maxWidth =
            320

        maxHeight =
            165

        scale =
            min (maxWidth / spanX) (maxHeight / spanZ)

        padding =
            8

        viewWidth =
            spanX * scale + 2 * padding

        viewHeight =
            spanZ * scale + 2 * padding

        projectX x =
            padding + (x - chart.bounds.minX) * scale

        projectZ z =
            padding + (z - chart.bounds.minZ) * scale

        palette =
            World.islandPalette chart.archipelago.map

        graticule =
            [ 0.25, 0.5, 0.75 ]
                |> List.concatMap
                    (\t ->
                        let
                            gx =
                                padding + t * spanX * scale

                            gz =
                                padding + t * spanZ * scale
                        in
                        [ Svg.line
                            [ SvgA.x1 (String.fromFloat gx)
                            , SvgA.y1 (String.fromFloat padding)
                            , SvgA.x2 (String.fromFloat gx)
                            , SvgA.y2 (String.fromFloat (viewHeight - padding))
                            , SvgA.stroke "rgba(255,255,255,0.06)"
                            , SvgA.strokeWidth "0.75"
                            ]
                            []
                        , Svg.line
                            [ SvgA.x1 (String.fromFloat padding)
                            , SvgA.y1 (String.fromFloat gz)
                            , SvgA.x2 (String.fromFloat (viewWidth - padding))
                            , SvgA.y2 (String.fromFloat gz)
                            , SvgA.stroke "rgba(255,255,255,0.06)"
                            , SvgA.strokeWidth "0.75"
                            ]
                            []
                        ]
                    )

        islandNodes =
            List.concatMap (viewIsland palette projectX projectZ scale) chart.islands

        legNodes =
            List.map2 Tuple.pair chart.routePoints (List.drop 1 chart.routePoints)
                |> List.map
                    (\( ( x1, z1 ), ( x2, z2 ) ) ->
                        Svg.line
                            [ SvgA.x1 (String.fromFloat (projectX x1))
                            , SvgA.y1 (String.fromFloat (projectZ z1))
                            , SvgA.x2 (String.fromFloat (projectX x2))
                            , SvgA.y2 (String.fromFloat (projectZ z2))
                            , SvgA.stroke "rgba(255,255,255,0.65)"
                            , SvgA.strokeWidth "1.5"
                            , SvgA.strokeDasharray "4 3"
                            , SvgA.strokeLinecap "round"
                            ]
                            []
                    )

        treasureNodes =
            chart.archipelago.islands
                |> List.filter (\isl -> isl.role == TreasureIsle)
                |> List.concatMap (viewTreasure (projectX << .x) (projectZ << .z))

        markerNodes =
            viewRouteMarkers projectX projectZ chart.routePoints

        compassNode =
            viewCompass (viewWidth - 20) 20 chart.archipelago.wind.direction
    in
    Svg.svg
        [ SvgA.viewBox ("0 0 " ++ String.fromFloat viewWidth ++ " " ++ String.fromFloat viewHeight)
        , SvgA.width "100%"
        , SvgA.preserveAspectRatio "xMidYMid meet"
        , SvgA.class "sails-nautical-chart rounded-xl"
        , Attr.attribute "role" "img"
        , Attr.attribute "aria-label" label
        , Attr.attribute "data-testid" "track-nautical-chart"
        ]
        (Svg.title [] [ Svg.text label ]
            :: Svg.rect
                [ SvgA.x "0"
                , SvgA.y "0"
                , SvgA.width (String.fromFloat viewWidth)
                , SvgA.height (String.fromFloat viewHeight)
                , SvgA.rx "8"
                , SvgA.fill "#07192c"
                , SvgA.stroke "rgba(255,255,255,0.10)"
                , SvgA.strokeWidth "1"
                ]
                []
            :: graticule
            ++ islandNodes
            ++ legNodes
            ++ treasureNodes
            ++ markerNodes
            ++ [ compassNode ]
        )


viewIsland : IslandPalette -> (Float -> Float) -> (Float -> Float) -> Float -> IslandShape -> List (Svg msg)
viewIsland palette projectX projectZ scale shape =
    let
        isl =
            shape.island

        halfSpan =
            0.5 * shape.span

        stepX =
            shape.span / toFloat shape.gridWidth

        stepZ =
            shape.span / toFloat shape.gridDepth

        originX =
            isl.x - halfSpan

        originZ =
            isl.z - halfSpan

        rectNode r =
            let
                wx =
                    originX + toFloat r.x0 * stepX

                wz =
                    originZ + toFloat r.z0 * stepZ

                ww =
                    toFloat r.w * stepX * scale

                wd =
                    toFloat r.d * stepZ * scale
            in
            Svg.rect
                [ SvgA.x (String.fromFloat (projectX wx))
                , SvgA.y (String.fromFloat (projectZ wz))
                , SvgA.width (String.fromFloat (max 0.8 ww))
                , SvgA.height (String.fromFloat (max 0.8 wd))
                , SvgA.fill (cssColour (tierColour palette r.tier))
                ]
                []

        pierNode p =
            Svg.line
                [ SvgA.x1 (String.fromFloat (projectX p.x0))
                , SvgA.y1 (String.fromFloat (projectZ p.z0))
                , SvgA.x2 (String.fromFloat (projectX p.x1))
                , SvgA.y2 (String.fromFloat (projectZ p.z1))
                , SvgA.stroke Brand.legoYellow
                , SvgA.strokeWidth "2.5"
                , SvgA.strokeLinecap "round"
                ]
                []
    in
    List.map rectNode shape.rects ++ List.map pierNode shape.piers


viewTreasure : (Island -> Float) -> (Island -> Float) -> Island -> List (Svg msg)
viewTreasure px pz isl =
    let
        cx =
            px isl

        cy =
            pz isl

        arm =
            3.2
    in
    [ Svg.line
        [ SvgA.x1 (String.fromFloat (cx - arm))
        , SvgA.y1 (String.fromFloat (cy - arm))
        , SvgA.x2 (String.fromFloat (cx + arm))
        , SvgA.y2 (String.fromFloat (cy + arm))
        , SvgA.stroke "#e63946"
        , SvgA.strokeWidth "1.8"
        , SvgA.strokeLinecap "round"
        ]
        []
    , Svg.line
        [ SvgA.x1 (String.fromFloat (cx - arm))
        , SvgA.y1 (String.fromFloat (cy + arm))
        , SvgA.x2 (String.fromFloat (cx + arm))
        , SvgA.y2 (String.fromFloat (cy - arm))
        , SvgA.stroke "#e63946"
        , SvgA.strokeWidth "1.8"
        , SvgA.strokeLinecap "round"
        ]
        []
    ]


viewRouteMarkers : (Float -> Float) -> (Float -> Float) -> List ( Float, Float ) -> List (Svg msg)
viewRouteMarkers projectX projectZ points =
    let
        lastIdx =
            List.length points - 1

        marker idx ( x, z ) =
            let
                cx =
                    projectX x

                cy =
                    projectZ z
            in
            if idx == 0 then
                [ Svg.circle
                    [ SvgA.cx (String.fromFloat cx)
                    , SvgA.cy (String.fromFloat cy)
                    , SvgA.r "4"
                    , SvgA.fill Brand.legoWhite
                    , SvgA.stroke "#07192c"
                    , SvgA.strokeWidth "1.5"
                    ]
                    []
                ]

            else if idx == lastIdx then
                [ Svg.circle
                    [ SvgA.cx (String.fromFloat cx)
                    , SvgA.cy (String.fromFloat cy)
                    , SvgA.r "5.5"
                    , SvgA.fill Brand.legoYellow
                    , SvgA.stroke "#07192c"
                    , SvgA.strokeWidth "1.5"
                    ]
                    []
                , Svg.circle
                    [ SvgA.cx (String.fromFloat cx)
                    , SvgA.cy (String.fromFloat cy)
                    , SvgA.r "2"
                    , SvgA.fill "#07192c"
                    ]
                    []
                ]

            else
                [ Svg.circle
                    [ SvgA.cx (String.fromFloat cx)
                    , SvgA.cy (String.fromFloat cy)
                    , SvgA.r "6.5"
                    , SvgA.fill "#0d2235"
                    , SvgA.stroke Brand.legoYellow
                    , SvgA.strokeWidth "1.5"
                    ]
                    []
                , Svg.text_
                    [ SvgA.x (String.fromFloat cx)
                    , SvgA.y (String.fromFloat (cy + 2.8))
                    , SvgA.textAnchor "middle"
                    , SvgA.fontSize "8"
                    , SvgA.fontWeight "bold"
                    , SvgA.fill Brand.legoWhite
                    ]
                    [ Svg.text (String.fromInt idx) ]
                ]
    in
    points
        |> List.indexedMap marker
        |> List.concat


viewCompass : Float -> Float -> Float -> Svg msg
viewCompass cx cy windDirection =
    let
        dx =
            sin (degrees windDirection)

        dz =
            cos (degrees windDirection)

        tipX =
            cx + 7.5 * dx

        tipY =
            cy + 7.5 * dz

        tailX =
            cx - 6 * dx

        tailY =
            cy - 6 * dz
    in
    Svg.g []
        [ Svg.circle
            [ SvgA.cx (String.fromFloat cx)
            , SvgA.cy (String.fromFloat cy)
            , SvgA.r "12"
            , SvgA.fill "rgba(13,34,53,0.8)"
            , SvgA.stroke "rgba(255,255,255,0.22)"
            , SvgA.strokeWidth "1"
            ]
            []
        , Svg.text_
            [ SvgA.x (String.fromFloat cx)
            , SvgA.y (String.fromFloat (cy - 13.5))
            , SvgA.textAnchor "middle"
            , SvgA.fontSize "6.5"
            , SvgA.fontWeight "bold"
            , SvgA.fill "rgba(255,255,255,0.55)"
            ]
            [ Svg.text "N" ]
        , Svg.line
            [ SvgA.x1 (String.fromFloat tailX)
            , SvgA.y1 (String.fromFloat tailY)
            , SvgA.x2 (String.fromFloat tipX)
            , SvgA.y2 (String.fromFloat tipY)
            , SvgA.stroke Brand.legoYellow
            , SvgA.strokeWidth "1.8"
            , SvgA.strokeLinecap "round"
            ]
            []
        , Svg.circle
            [ SvgA.cx (String.fromFloat tipX)
            , SvgA.cy (String.fromFloat tipY)
            , SvgA.r "2"
            , SvgA.fill Brand.legoYellow
            ]
            []
        ]


tierColour : IslandPalette -> Tier -> Vec3
tierColour palette tier =
    case tier of
        Beach ->
            BrickLook.colour palette.beach

        Shore ->
            BrickLook.colour palette.shore

        Grass ->
            BrickLook.colour palette.grass

        Hill ->
            BrickLook.colour palette.hill


cssColour : Vec3 -> String
cssColour colour =
    let
        channel value =
            String.fromInt (round (255 * clamp 0 1 value))
    in
    "rgb(" ++ channel (Vec3.getX colour) ++ "," ++ channel (Vec3.getY colour) ++ "," ++ channel (Vec3.getZ colour) ++ ")"
