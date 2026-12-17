module Sails.Toast exposing
    ( Toast(..)
    , isIconized
    , kindKey
    , label
    , roleChange
    , view
    )

{-| Typed Sailing HUD toasts: icon-based badges for all gameplay, combat and change-of-host
notifications (with hidden/aria-label localized text for accessibility), plus
icon+text badges for rare system recovery and network error notices.
-}

import FeatherIcons
import Game.HudScale as HudScale
import Game.Multiplayer exposing (Connection, RoleChange(..))
import Html exposing (Html, span, text)
import Html.Attributes as Attr
import I18n exposing (Language)
import Sails.I18n as T
import Sails.Types exposing (Faction(..))
import Svg exposing (Svg)
import Svg.Attributes as SA


{-| All Sailing HUD toast notifications.
-}
type Toast
    = AnchorDropped
    | AnchorWeighed
    | HarbourDocked Int Int Int
    | TreasureFound Int
    | CannonHit
    | HullDamaged Int
    | ReefScrape
    | FactionSunk Faction Int
    | PeacefulSunk Int
    | FactionBoarding Faction Int
    | HarbourSmashed
    | GhostShipAppeared
    | GhostShipBanished
    | Shipwrecked
    | BandLanded Faction
    | PartyCaught Int
    | StandardSeized Faction
    | StandardDropped Faction
    | StandardRepatriated Faction
    | PlotBusy
    | NowHosting String
    | NewHost String
    | RejoinedCrew String
    | ResumedVoyage
    | GraphicsRestoring
    | GraphicsFailed
    | NetworkError String


{-| The toast announcing a room's change of host (`connection.change`), if
any: this page hosts the room now, another player does, or a reloaded host
found its room taken over and rejoined the crew.
-}
roleChange : Connection -> Maybe Toast
roleChange connection =
    case connection.change of
        BecameHost ->
            Just (NowHosting connection.roomId)

        HostChanged ->
            Just (NewHost connection.changeName)

        RejoinedAsPlayer ->
            Just (RejoinedCrew connection.changeName)

        NoChange ->
            Nothing


{-| Whether a toast renders purely with icon(s) and compact numbers (`True`),
rather than displaying a full sentence (`False`).
-}
isIconized : Toast -> Bool
isIconized toast =
    case toast of
        ResumedVoyage ->
            False

        GraphicsRestoring ->
            False

        GraphicsFailed ->
            False

        NetworkError _ ->
            False

        _ ->
            True


{-| Stable identifier for the toast kind, exposed as `data-toast-kind`.
-}
kindKey : Toast -> String
kindKey toast =
    case toast of
        AnchorDropped ->
            "anchor-dropped"

        AnchorWeighed ->
            "anchor-weighed"

        HarbourDocked _ _ _ ->
            "harbour-docked"

        TreasureFound _ ->
            "treasure-found"

        CannonHit ->
            "cannon-hit"

        HullDamaged _ ->
            "hull-damaged"

        ReefScrape ->
            "reef-scrape"

        FactionSunk _ _ ->
            "faction-sunk"

        PeacefulSunk _ ->
            "peaceful-sunk"

        FactionBoarding _ _ ->
            "faction-boarding"

        HarbourSmashed ->
            "harbour-smashed"

        GhostShipAppeared ->
            "ghost-ship-appeared"

        GhostShipBanished ->
            "ghost-ship-banished"

        Shipwrecked ->
            "shipwrecked"

        BandLanded _ ->
            "band-landed"

        PartyCaught _ ->
            "party-caught"

        StandardSeized _ ->
            "standard-seized"

        StandardDropped _ ->
            "standard-dropped"

        StandardRepatriated _ ->
            "standard-repatriated"

        PlotBusy ->
            "plot-busy"

        NowHosting _ ->
            "now-hosting"

        NewHost _ ->
            "new-host"

        RejoinedCrew _ ->
            "rejoined-crew"

        ResumedVoyage ->
            "resumed-voyage"

        GraphicsRestoring ->
            "graphics-restoring"

        GraphicsFailed ->
            "graphics-failed"

        NetworkError _ ->
            "network-error"


{-| Localized accessible text description of a toast notification.
-}
label : Language -> Toast -> String
label language toast =
    case toast of
        AnchorDropped ->
            T.anchorDroppedToast language

        AnchorWeighed ->
            T.anchorWeighedToast language

        HarbourDocked n total coins ->
            T.harbourToast language n total ++ " · " ++ T.coinsGained language coins

        TreasureFound coins ->
            T.treasureToast language coins

        CannonHit ->
            T.hitToast language

        HullDamaged pct ->
            T.hullDamagedToast language pct

        ReefScrape ->
            T.reefScrapeToast language

        FactionSunk faction coins ->
            T.factionSunkToast faction language ++ " " ++ T.coinsGained language coins

        PeacefulSunk coins ->
            T.peacefulSunkToast language coins

        FactionBoarding faction coins ->
            T.factionBoardingToast faction language ++ " " ++ T.coinsGained language coins

        HarbourSmashed ->
            T.harbourSmashedToast language

        GhostShipAppeared ->
            T.ghostShipAppearedToast language

        GhostShipBanished ->
            T.ghostShipBanishedToast language

        Shipwrecked ->
            T.shipwrecked language

        BandLanded faction ->
            T.bandLandedToast faction language

        PartyCaught coins ->
            T.partyCaughtToast language coins

        StandardSeized faction ->
            T.standardSeizedToast faction language

        StandardDropped faction ->
            T.standardDroppedToast faction language

        StandardRepatriated faction ->
            T.standardRepatriatedToast faction language

        PlotBusy ->
            T.plotBusyToast language

        NowHosting roomId ->
            (T.connectionLabels language).becameHost roomId

        NewHost name ->
            (T.connectionLabels language).hostChanged name

        RejoinedCrew name ->
            (T.connectionLabels language).rejoinedAsPlayer name

        ResumedVoyage ->
            T.resumedVoyageToast language

        GraphicsRestoring ->
            T.graphicsRestoring language

        GraphicsFailed ->
            T.graphicsFailed language

        NetworkError err ->
            err


{-| Render a Sailing HUD toast pill with icon badges (or icon + text for
rare system/error notices) plus an `sr-only` localized phrase for live-region
announcements. Its text is `hud-toast-text` and its icons `hud-icon`
(`Game.HudScale`), sized to the view it sits in (the HUD root's `hud-scope`),
so a toast is as legible on a desktop screen as on a phone and each half of
a split screen sizes its own; its padding and gaps are in `em` to match.
-}
view : Language -> Toast -> Html msg
view language toast =
    let
        textLabel =
            label language toast

        modeStr =
            if isIconized toast then
                "icon"

            else
                "text"

        factionClass f =
            case f of
                Pirates ->
                    "text-amber-300"

                BlueCoats ->
                    "text-sky-400"

                RedCoats ->
                    "text-rose-400"

        -- Sized to the toast's text (`hud-icon`), which follows the view.
        iconNode colorClass icon =
            HudScale.icon colorClass icon

        coinDelta isGain amount =
            let
                sign =
                    if isGain then
                        "+"

                    else
                        "-"

                tone =
                    if isGain then
                        "text-brand-yellow"

                    else
                        "text-rose-400"
            in
            span [ Attr.class ("inline-flex items-center gap-[0.2em] font-black text-[0.9em] tabular-nums " ++ tone), Attr.attribute "aria-hidden" "true" ]
                [ iconNode tone coinIcon
                , text (sign ++ String.fromInt amount)
                ]

        body =
            case toast of
                AnchorDropped ->
                    [ iconNode "text-brand-yellow" FeatherIcons.anchor
                    , iconNode "text-sky-300" FeatherIcons.arrowDown
                    ]

                AnchorWeighed ->
                    [ iconNode "text-brand-yellow" FeatherIcons.anchor
                    , iconNode "text-emerald-400" FeatherIcons.arrowUp
                    ]

                HarbourDocked n total coins ->
                    [ iconNode "text-emerald-400" FeatherIcons.mapPin
                    , span [ Attr.class "font-black text-[0.9em] tabular-nums text-white", Attr.attribute "aria-hidden" "true" ]
                        [ text (String.fromInt n ++ "/" ++ String.fromInt total) ]
                    , span [ Attr.class "text-white/40", Attr.attribute "aria-hidden" "true" ] [ text "·" ]
                    , coinDelta True coins
                    ]

                TreasureFound coins ->
                    [ iconNode "text-amber-300" chestIcon
                    , coinDelta True coins
                    ]

                CannonHit ->
                    [ iconNode "text-brand-yellow" burstIcon ]

                HullDamaged pct ->
                    let
                        tone =
                            if pct <= 35 then
                                "text-rose-400"

                            else
                                "text-amber-300"
                    in
                    [ iconNode tone FeatherIcons.shieldOff
                    , span [ Attr.class ("font-black text-[0.9em] tabular-nums " ++ tone), Attr.attribute "aria-hidden" "true" ]
                        [ text (String.fromInt pct ++ "%") ]
                    ]

                ReefScrape ->
                    [ iconNode "text-sky-300" reefIcon
                    , iconNode "text-amber-300" FeatherIcons.alertTriangle
                    ]

                FactionSunk faction coins ->
                    [ iconNode (factionClass faction) shipIcon
                    , iconNode "text-rose-400" FeatherIcons.x
                    , coinDelta True coins
                    ]

                PeacefulSunk coins ->
                    [ iconNode "text-slate-100" shipIcon
                    , iconNode "text-rose-400" FeatherIcons.x
                    , coinDelta False coins
                    ]

                FactionBoarding faction coins ->
                    [ iconNode (factionClass faction) swordsIcon
                    , coinDelta True coins
                    ]

                HarbourSmashed ->
                    [ iconNode "text-rose-400" brokenPierIcon
                    , iconNode "text-rose-400" FeatherIcons.x
                    ]

                GhostShipAppeared ->
                    [ iconNode "text-cyan-300" ghostIcon
                    , iconNode "text-cyan-300" FeatherIcons.alertCircle
                    ]

                GhostShipBanished ->
                    [ iconNode "text-cyan-300" ghostIcon
                    , iconNode "text-emerald-400" FeatherIcons.check
                    ]

                Shipwrecked ->
                    [ iconNode "text-rose-400" shipIcon
                    , iconNode "text-rose-400" FeatherIcons.x
                    ]

                BandLanded faction ->
                    [ iconNode (factionClass faction) swordsIcon
                    , iconNode (factionClass faction) footprintsIcon
                    , iconNode "text-rose-400" FeatherIcons.alertCircle
                    ]

                PartyCaught coins ->
                    iconNode "text-amber-300" FeatherIcons.users
                        :: iconNode "text-rose-400" FeatherIcons.x
                        :: (if coins > 0 then
                                [ coinDelta False coins ]

                            else
                                []
                           )

                StandardSeized faction ->
                    [ iconNode (factionClass faction) FeatherIcons.flag
                    , iconNode "text-white/80" FeatherIcons.arrowRight
                    , iconNode "text-brand-yellow" citadelIcon
                    ]

                StandardDropped faction ->
                    [ iconNode (factionClass faction) FeatherIcons.flag
                    , iconNode "text-sky-300" FeatherIcons.arrowDown
                    ]

                StandardRepatriated faction ->
                    [ iconNode (factionClass faction) FeatherIcons.flag
                    , iconNode "text-brand-yellow" citadelIcon
                    , iconNode "text-emerald-400" FeatherIcons.check
                    ]

                PlotBusy ->
                    [ iconNode "text-amber-300" hammerBrickIcon
                    , iconNode "text-amber-300" FeatherIcons.lock
                    ]

                NowHosting _ ->
                    [ iconNode "text-brand-yellow" crownIcon
                    , iconNode "text-emerald-400" FeatherIcons.check
                    ]

                NewHost _ ->
                    [ iconNode "text-sky-300" crownIcon
                    , iconNode "text-white/80" FeatherIcons.repeat
                    ]

                RejoinedCrew _ ->
                    [ iconNode "text-emerald-400" FeatherIcons.logIn
                    , iconNode "text-amber-300" FeatherIcons.users
                    ]

                ResumedVoyage ->
                    [ iconNode "text-brand-yellow" FeatherIcons.compass
                    , span [ Attr.class "text-[0.8em] font-extrabold text-brand-yellow", Attr.attribute "aria-hidden" "true" ]
                        [ text textLabel ]
                    ]

                GraphicsRestoring ->
                    [ iconNode "text-amber-300" FeatherIcons.refreshCw
                    , span [ Attr.class "text-[0.8em] font-extrabold text-amber-300", Attr.attribute "aria-hidden" "true" ]
                        [ text textLabel ]
                    ]

                GraphicsFailed ->
                    [ iconNode "text-rose-400" FeatherIcons.alertTriangle
                    , span [ Attr.class "text-[0.8em] font-extrabold text-rose-300", Attr.attribute "aria-hidden" "true" ]
                        [ text textLabel ]
                    ]

                NetworkError err ->
                    [ iconNode "text-rose-400" FeatherIcons.wifiOff
                    , span [ Attr.class "text-[0.8em] font-extrabold text-rose-300", Attr.attribute "aria-hidden" "true" ]
                        [ text err ]
                    ]
    in
    span
        [ Attr.class ("inline-flex items-center gap-[0.4em] px-[0.9em] py-[0.3em] rounded-full bg-brand/85 border border-white/15 text-brand-yellow font-black tracking-wide shadow-lg " ++ HudScale.toastTextClass)
        , Attr.attribute "data-testid" "hud-toast"
        , Attr.attribute "data-toast-kind" (kindKey toast)
        , Attr.attribute "data-toast-mode" modeStr
        , Attr.attribute "aria-label" textLabel
        ]
        (body ++ [ span [ Attr.class "sr-only" ] [ text textLabel ] ])


path : String -> Svg Never
path d =
    Svg.path [ SA.d d ] []


shipIcon : FeatherIcons.Icon
shipIcon =
    FeatherIcons.customIcon
        [ path "M3 16l3 4h12l3-4H3z"
        , path "M12 4v12"
        , path "M12 5l6 8h-6"
        , path "M11 7L6 13h5"
        ]


swordsIcon : FeatherIcons.Icon
swordsIcon =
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


coinIcon : FeatherIcons.Icon
coinIcon =
    FeatherIcons.customIcon
        [ Svg.circle [ SA.cx "12", SA.cy "12", SA.r "8" ] []
        , path "M12 8v8"
        ]


chestIcon : FeatherIcons.Icon
chestIcon =
    FeatherIcons.customIcon
        [ Svg.rect [ SA.x "3", SA.y "8", SA.width "18", SA.height "12", SA.rx "2" ] []
        , path "M3 12h18"
        , path "M12 10v4"
        ]


brokenPierIcon : FeatherIcons.Icon
brokenPierIcon =
    FeatherIcons.customIcon
        [ path "M3 10h7l2 3h2l2-3h5"
        , path "M6 10v9"
        , path "M18 10v9"
        ]


ghostIcon : FeatherIcons.Icon
ghostIcon =
    FeatherIcons.customIcon
        [ path "M12 3a7 7 0 0 0-7 7v10l2.5-2 2.5 2 2-2 2 2 2.5-2 2.5 2V10a7 7 0 0 0-7-7z"
        , path "M9 10h.01"
        , path "M15 10h.01"
        ]


citadelIcon : FeatherIcons.Icon
citadelIcon =
    FeatherIcons.customIcon
        [ path "M4 20V8h4V5h3v3h2V5h3v3h4v12H4z"
        , path "M10 20v-5h4v5"
        ]


reefIcon : FeatherIcons.Icon
reefIcon =
    FeatherIcons.customIcon
        [ path "M4 17l4-6 3 4 4-7 5 9"
        , path "M2 20c2-1 4 1 6 0s4-1 6 0 4 1 6 0"
        ]


burstIcon : FeatherIcons.Icon
burstIcon =
    FeatherIcons.customIcon
        [ path "M12 2l2.4 5.2L20 6l-2.8 5L22 14l-5.6 1.5L18 21l-5-3.2L8 21l1.2-5.5L3 14l4.8-3L5 6l5.6 1.2L12 2z"
        ]


footprintsIcon : FeatherIcons.Icon
footprintsIcon =
    FeatherIcons.customIcon
        [ Svg.circle [ SA.cx "8", SA.cy "8", SA.r "2.5" ] []
        , path "M7 13c0-1 2-1 2 0v2H7v-2z"
        , Svg.circle [ SA.cx "16", SA.cy "11", SA.r "2.5" ] []
        , path "M15 16c0-1 2-1 2 0v2h-2v-2z"
        ]


hammerBrickIcon : FeatherIcons.Icon
hammerBrickIcon =
    FeatherIcons.customIcon
        [ Svg.rect [ SA.x "3", SA.y "13", SA.width "18", SA.height "7", SA.rx "1" ] []
        , path "M7 13v-2h4v2"
        , path "M13 13v-2h4v2"
        , path "M12 10V4"
        , path "M9 4h6"
        ]


crownIcon : FeatherIcons.Icon
crownIcon =
    FeatherIcons.customIcon
        [ path "M3 18h18"
        , path "M4 15L3 6l5 4 4-6 4 6 5-4-1 9H4z"
        ]
