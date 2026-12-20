module Sails.HUD exposing
    ( HudActions
    , HudConfig
    , RoomShare
    , Side(..)
    , TradeModalView
    , healthColours
    , helpDialogId
    , roomQrButtonId
    , roomQrDialogId
    , showSteerButtons
    , viewHud
    , viewMinimalHealth
    , viewSailBadge
    , viewWrecked
    , viewWreckedWith
    , wreckedSailAgainId
    )

{-| Touch-first race HUD, a glanceable dashboard as in Brick Racer.

Top left: the coins won (the score, `Sails.Coins`), the wind
arrow, the sail badge and the hull's health; while the ship lies at anchor
an Exit button joins them, the way out of a race. Top right: the icon-only
sound and music toggles; there is no pause. Bottom left: while
tilt steering is off (no sensor, permission refused, or not a phone), big
left/right steering buttons; phones always steer by tilt. Bottom right: the
anchor button. On a phone (`pointer-coarse`) the anchor moves to the bottom
left, above which the steering buttons sit, and a fire button takes the
bottom right. While the land party may go ashore a "Land party" button stacks
above the anchor; while it is ashore a "Return to ship" button takes the
anchor's place and a held "Walk" button (phones only, as the fire button)
the fire button's, and the steering buttons turn the party. The steering
buttons hide while the ship lies at anchor with the party aboard, so they
do not overlap that stack on a phone. The middle of the screen stays clear for the boat in both
portrait and landscape. Steering buttons react to pointer down/up so they
can be held.

In an online room (`room`) the HUD is the same minimal one, with one more
icon button at the top right, before the sound toggle: the room's QR code
(`viewRoomQrModal`), the room link with the readable room code printed large
under it, for the other players to scan. The room code is shown nowhere else
in the HUD.

-}

import DesignTokens.Colors as Brand
import FeatherIcons
import Game.HudScale as HudScale
import Game.XboxHints as XboxHints exposing (Button(..))
import Html exposing (Html, button, div, span, text)
import Html.Attributes as Attr
import Html.Events as Events
import Html.Lazy
import I18n exposing (Language(..))
import Json.Decode as Decode
import QRCode
import Sails.Hull as Hull exposing (Hull)
import Sails.I18n as T
import Sails.Physics as Physics
import Sails.QrShare as QrShare
import Sails.Toast as Toast exposing (Toast)
import Sails.Trading as Trading exposing (Good(..), Offer(..))
import Sails.Types exposing (Course, CourseProgress, SailingState, Wind)
import Svg
import Svg.Attributes as SA


type Side
    = Left
    | Right


type alias HudActions msg =
    { onSteer : Side -> Bool -> msg
    , onRaiseSail : msg
    , onLowerSail : msg
    , onToggleMute : msg
    , onToggleMusic : msg
    , onToggleHelp : msg
    , onRestart : msg
    , onExit : msg
    , onDropAnchor : msg
    , onFire : msg
    , onLandParty : msg
    , onReturnToShip : msg
    , onWalk : Bool -> msg
    , onOpenTrade : msg
    , onCloseTrade : msg
    , onConfirmDefaultTrade : msg
    , onBuyGood : Good -> msg
    , onSellGood : Good -> msg
    , onBuildPlot : msg
    }


{-| View model for the harbour trading modal.
-}
type alias TradeModalView =
    { market : Trading.Market
    , trading : Trading.TradingState
    , coins : Int
    , defaultOffer : Trading.Offer
    }


{-| Everything the race HUD shows (`viewHud`): the run, the boat, the
wind and weather, the controls' state, whether the land party may go ashore
(`canLand`) or is ashore (`ashore`), and the messages its buttons send.
-}
type alias HudConfig msg =
    { progress : CourseProgress
    , course : Course
    , state : SailingState
    , cameraYaw : Float
    , cannonReady : Bool
    , touchShoot : Bool
    , audioMuted : Bool
    , musicMuted : Bool
    , tilt : { available : Bool, enabled : Bool }
    , toast : Maybe Toast
    , sailLevel : Int
    , wind : Wind
    , weather : Maybe String
    , flash : Float
    , hull : Hull
    , hazards : { rocks : Bool, pounding : Bool }
    , language : Language
    , isMobile : Bool
    , canAnchor : Bool
    , isAnchored : Bool
    , canLand : Bool
    , ashore : Bool
    , showHelp : Bool
    , room : Maybe (RoomShare msg)
    , canTrade : Bool
    , tradeModal : Maybe TradeModalView
    , canBuildPlot : Maybe { plotId : String, isBuilt : Bool }
    , xboxConnected : Bool
    , tradeCursor : Int
    , actions : HudActions msg
    }


{-| The online room of a room game, for the HUD's room QR button and its
dialog: the room code, the room link (`#room=<code>` on the page, as the
copy-link button shares it), whether the QR dialog is open and the messages
that open or close it and copy the link.
-}
type alias RoomShare msg =
    { code : String
    , link : String
    , showQr : Bool
    , onToggleQr : msg
    , onCopyLink : msg
    }


{-| The race HUD over one view. Its root is the view's `hud-scope`
(`Game.HudScale`), so its notifications size themselves to the view, not
the window: each half of a split screen has its own.
-}
viewHud :
    HudConfig msg
    -> Html msg
viewHud cfg =
    div
        [ -- `hud-scope`: the toast sizes itself to this view (`Game.HudScale`).
          Attr.class ("absolute inset-0 z-20 pointer-events-none select-none overflow-hidden text-white " ++ HudScale.scopeClass)
        , Attr.attribute "data-testid" "hud-overlay"
        , Attr.style "padding" "max(8px, env(safe-area-inset-top)) max(8px, env(safe-area-inset-right)) max(10px, env(safe-area-inset-bottom)) max(8px, env(safe-area-inset-left))"
        ]
        [ viewFlash cfg.flash
        , div [ Attr.class "relative w-full h-full" ]
            [ div
                [ Attr.class "absolute top-0 left-0 right-0 z-30 flex justify-between items-start gap-2 pointer-events-none"
                , Attr.attribute "data-testid" "hud-top-bar"
                ]
                [ viewTopLeftButtons cfg
                , viewTopRightButtons cfg.xboxConnected cfg.language cfg.audioMuted cfg.musicMuted cfg.room cfg.actions
                ]
            , viewToast cfg.language cfg.toast
            , div
                [ Attr.class "absolute bottom-0 left-0 flex flex-col items-start gap-2 pointer-events-auto pointer-coarse:bottom-24"
                , Attr.attribute "data-testid" "hud-steer-controls"
                ]
                [ if showSteerButtons cfg.tilt && (cfg.ashore || not cfg.isAnchored) then
                    viewSteerButtons cfg.xboxConnected cfg.language cfg.actions

                  else
                    text ""
                ]
            , div
                [ Attr.class "absolute inset-x-0 bottom-0 flex items-end justify-end gap-2 pointer-events-none pointer-coarse:justify-between"
                , Attr.attribute "data-testid" "hud-action-container"
                ]
                -- The exit button sits next to the anchor's slot, on the side
                -- towards the centre, so the anchor itself never moves.
                (let
                    ( anchorSlot, rest ) =
                        if cfg.ashore then
                            ( case cfg.canBuildPlot of
                                Just plot ->
                                    [ div [ Attr.class "flex flex-col items-center gap-2 pointer-events-none" ]
                                        [ buildPlotButton cfg.xboxConnected cfg.language plot.isBuilt cfg.actions.onBuildPlot
                                        , returnToShipButton cfg
                                        ]
                                    ]

                                Nothing ->
                                    [ returnToShipButton cfg ]
                            , [ walkButton cfg ]
                            )

                        else if cfg.canLand then
                            ( [ div [ Attr.class "flex flex-col items-center gap-2 pointer-events-none" ]
                                    [ landPartyButton cfg
                                    , anchorButton cfg
                                    ]
                              ]
                            , [ fireButton cfg ]
                            )

                        else
                            ( [ anchorButton cfg ], [ fireButton cfg ] )

                    trade =
                        if cfg.isAnchored && cfg.canTrade && not cfg.ashore then
                            [ tradeButton cfg ]

                        else
                            []

                    exit =
                        if cfg.isAnchored then
                            [ exitButton cfg ]

                        else
                            []
                 in
                 anchorSlot ++ trade ++ exit ++ rest
                )
            , viewHelpModal cfg.xboxConnected cfg.language cfg.isMobile cfg.showHelp cfg.actions.onToggleHelp
            , case cfg.room of
                Just room ->
                    viewRoomQrModal cfg.language room

                Nothing ->
                    text ""
            , viewTradeModal cfg.xboxConnected cfg.tradeCursor cfg.language cfg.actions cfg.tradeModal
            ]
        ]


{-| The colours of the top-left hull meter in each health state (see
`Sails.Hull.healthState`): the shield icon's and the bar's classes. Ok keeps
the usual sky shield and green bar; Caution is the brand yellow, Hurt orange
and Danger red (pulsing). All are light enough to read on the meter's dark
slate panel.
-}
healthColours : Hull.HealthState -> { icon : String, bar : String }
healthColours state =
    case state of
        Hull.HealthOk ->
            { icon = "text-sky-300", bar = "bg-emerald-400" }

        Hull.HealthCaution ->
            { icon = "text-brand-yellow", bar = "bg-brand-yellow" }

        Hull.HealthHurt ->
            { icon = "text-orange-400", bar = "bg-orange-500" }

        Hull.HealthDanger ->
            { icon = "text-red-400", bar = "bg-red-500" }


{-| Sleek, minimal graphical health bar shown in top-left only when the hull
is damaged, coloured by its health state (`healthColours`), which it also
carries in `data-health-state` and tells screen readers in its aria-label.
-}
viewMinimalHealth : Language -> Hull -> Html msg
viewMinimalHealth language hull =
    let
        hp =
            hull.health / Hull.maxHealth

        state =
            Hull.healthState hull

        colours =
            healthColours state

        label =
            T.hullLabel language
                ++ " "
                ++ String.fromInt (Hull.percent hull)
                ++ " %: "
                ++ T.hullStateText language (Hull.healthStateName state)
    in
    if hp < 0.99 then
        div
            [ Attr.class "flex items-center gap-2 px-3 py-1.5 rounded-2xl bg-slate-900/80 border border-white/10 shadow-lg"
            , Attr.attribute "data-testid" "hull-meter"
            , Attr.attribute "data-health-state" (Hull.healthStateName state)
            , Attr.attribute "role" "img"
            , Attr.attribute "aria-label" label
            , Attr.title label
            ]
            [ FeatherIcons.shield
                |> FeatherIcons.withSize 16
                |> FeatherIcons.toHtml [ SA.class colours.icon ]
            , div [ Attr.class "w-20 h-2 rounded-full bg-slate-700 overflow-hidden" ]
                [ div
                    [ Attr.class ("h-full transition-colors duration-300 " ++ colours.bar)
                    , Attr.style "width" (String.fromFloat (hp * 100) ++ "%")
                    ]
                    []
                ]
            ]

    else
        text ""


{-| The look of a HUD panel. The race HUD's panels and buttons have no
`backdrop-blur-*`: they sit over the 3D canvas, which redraws every frame,
so each blurred layer would be blurred again every frame on a GPU layer of
its own (iOS Safari keeps one per element). Their backgrounds are nearly
opaque anyway; only the modal backdrops (help, room QR) blur, while open.
-}
panel : String
panel =
    "bg-brand/85 border border-white/10 shadow-lg rounded-2xl"


{-| The whole screen lights up for a moment when lightning strikes.
-}
viewFlash : Float -> Html msg
viewFlash flash =
    if flash > 0.02 then
        div
            [ Attr.class "absolute inset-0 bg-white"
            , Attr.style "opacity" (String.fromFloat (0.45 * flash))
            ]
            []

    else
        text ""


iconButton : List (Html.Attribute msg) -> String -> FeatherIcons.Icon -> Html msg
iconButton attrs label icon =
    button
        ([ Attr.type_ "button"
         , Attr.title label
         , Attr.attribute "aria-label" label
         , Attr.style "touch-action" "manipulation"
         , Attr.style "-webkit-user-select" "none"
         , Attr.style "user-select" "none"
         , Attr.class "w-11 h-11 flex items-center justify-center rounded-xl bg-slate-900/80 border border-white/10 active:bg-slate-700 text-white cursor-pointer pointer-events-auto shadow-md"
         ]
            ++ attrs
        )
        [ icon |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml [] ]


{-| Top left: the coins, the wind (direction and speed), the sail setting, and
minimal hull health. The exit button is with the anchor, not here.
-}
viewTopLeftButtons :
    { a
        | language : Language
        , hull : Hull
        , isAnchored : Bool
        , wind : Wind
        , cameraYaw : Float
        , sailLevel : Int
        , state : SailingState
        , progress : CourseProgress
    }
    -> Html msg
viewTopLeftButtons { language, hull, isAnchored, wind, cameraYaw, sailLevel, state, progress } =
    div [ Attr.class "flex items-center gap-1.5 pointer-events-auto shrink-0", Attr.attribute "data-testid" "hud-top-left" ]
        [ viewCoinBadge language progress.coins
        , viewWindBadge language cameraYaw wind
        , viewSailBadge language isAnchored sailLevel state.sail
        , viewMinimalHealth language hull
        ]


{-| The music toggle: a note icon (slashed when muted), in the same button
style as the mute toggle. It only silences the music; the effects keep their
own mute.
-}
viewMusicButton : Language -> Bool -> msg -> Html msg
viewMusicButton language musicMuted onToggle =
    iconButton
        [ Events.onClick onToggle
        , Attr.attribute "data-testid" "hud-music-mute"
        , Attr.attribute "aria-pressed"
            (if musicMuted then
                "true"

             else
                "false"
            )
        ]
        (T.musicLabel language musicMuted)
        (if musicMuted then
            musicOffIcon

         else
            FeatherIcons.music
        )


{-| Feather's music note with a diagonal slash, matching `FeatherIcons.volumeX`
and `FeatherIcons.bellOff` when music is muted.
-}
musicOffIcon : FeatherIcons.Icon
musicOffIcon =
    FeatherIcons.customIcon
        [ Svg.path [ SA.d "M9 18V5l12-2v13" ] []
        , Svg.circle [ SA.cx "6", SA.cy "18", SA.r "3" ] []
        , Svg.circle [ SA.cx "18", SA.cy "16", SA.r "3" ] []
        , Svg.line [ SA.x1 "2", SA.y1 "2", SA.x2 "22", SA.y2 "22" ] []
        ]


{-| The wind as an arrow (pointing where it blows to, turned to the camera's
view) and its speed in knots.
-}
viewWindBadge : Language -> Float -> Wind -> Html msg
viewWindBadge language cameraYaw wind =
    div
        [ Attr.class (panel ++ " px-2 py-1 flex items-center gap-1.5 text-[11px] font-bold text-sky-200")
        , Attr.attribute "data-testid" "wind-indicator"
        , Attr.attribute "role" "img"
        , Attr.attribute "aria-label" (T.windDirection language)
        , Attr.title (T.windDirection language)
        ]
        [ span
            [ Attr.class "inline-flex"
            , Attr.style "transform" ("rotate(" ++ String.fromFloat (cameraYaw - wind.direction) ++ "deg)")
            ]
            [ FeatherIcons.arrowUp |> FeatherIcons.withSize 16 |> FeatherIcons.toHtml [] ]
        , windBars wind.speed
        ]


{-| The sail setting beside the wind: a sail icon (`sailIcon`) and five
rising bars, in the wind badge's style, lit as far as the sail is hoisted.
The level's name (Down, Storm, Reefed, Full, Press, see
`Sails.Physics.sailLevels`) is not shown, only told in the title and the
aria-label and kept in `data-sail-level`. `hoist` is the boat's eased sail
share (0 lowered, 1 full, 1.2 pressed), so the bars follow the sail as it
goes up or down. At anchor the sail shows lowered.
-}
viewSailBadge : Language -> Bool -> Int -> Float -> Html msg
viewSailBadge language isAnchored sailLevel hoist =
    let
        ( name, shownHoist ) =
            if isAnchored then
                ( "Down", 0 )

            else
                ( Tuple.first (Physics.sailLevel sailLevel), hoist )

        lit =
            clamp 0 5 (round (shownHoist / 1.2 * 5))

        label =
            T.sailStatusLabel language ++ ": " ++ T.sailLevelName language name
    in
    div
        [ Attr.class (panel ++ " px-2 py-1 flex items-center gap-1.5 text-[11px] font-bold text-sky-200")
        , Attr.attribute "data-testid" "sail-status"
        , Attr.attribute "data-sail-level" name
        , Attr.attribute "role" "img"
        , Attr.title label
        , Attr.attribute "aria-label" label
        ]
        [ span [ Attr.class "inline-flex", Attr.attribute "data-testid" "sail-icon" ]
            [ sailIcon |> FeatherIcons.withSize 16 |> FeatherIcons.toHtml [] ]
        , levelBars "sail-bars" lit
        ]


{-| A sail in Feather's line style (Feather has no sail icon; its `wind`,
`navigation`, `anchor` and `flag` mean other things here): a mast, one tall
triangular mainsail from its masthead to the boom and the hull's sheer
under it. Drawn in the text colour, as the wind badge's arrow.
-}
sailIcon : FeatherIcons.Icon
sailIcon =
    FeatherIcons.customIcon
        [ Svg.line [ SA.x1 "11", SA.y1 "2", SA.x2 "11", SA.y2 "18" ] []
        , Svg.path [ SA.d "M11 3 L19 16 L11 16 Z" ] []
        , Svg.path [ SA.d "M3 19 L21 19 L18 22 L6 22 Z" ] []
        ]


{-| The wind's strength as five rising bars: one bar lit for each 3.2 m/s of
wind, so a light breeze lights one or two and a gale lights all five.
-}
windBars : Float -> Html msg
windBars speed =
    let
        lit =
            clamp 1 5 (round (speed / 3.2))
    in
    levelBars "wind-bars" lit


{-| Five rising bars with the first `lit` of them lit, the meter of the wind
and sail badges.
-}
levelBars : String -> Int -> Html msg
levelBars testId lit =
    div [ Attr.class "flex items-end gap-0.5 h-4", Attr.attribute "data-testid" testId ]
        (List.map
            (\bar ->
                div
                    [ Attr.class
                        ("w-1 rounded-sm "
                            ++ (if bar <= lit then
                                    "bg-sky-300"

                                else
                                    "bg-white/15"
                               )
                        )
                    , Attr.style "height" (String.fromInt (bar * 3) ++ "px")
                    ]
                    []
            )
            (List.range 1 5)
        )


{-| Top right: in a room game the room QR button, then the music toggle, the
mute toggle (effects), and the controls help button (`viewHelpModal`, also
toggled by the ? and H keys).

The buttons toggle on `click` only. A `pointerdown` handler as well would
send the toggle twice on one tap (pointerdown, then the click that follows
it): the mute flipped back at once. `touch-action: manipulation` (in
`iconButton`) keeps the click quick on phones.

-}
viewTopRightButtons :
    Bool
    -> Language
    -> Bool
    -> Bool
    -> Maybe (RoomShare msg)
    -> HudActions msg
    -> Html msg
viewTopRightButtons xboxConnected language audioMuted musicMuted room actions =
    div [ Attr.class "flex items-center gap-1.5 pointer-events-auto shrink-0", Attr.attribute "data-testid" "hud-top-right" ]
        [ case room of
            Just r ->
                iconButton
                    [ Events.onClick r.onToggleQr
                    , Attr.attribute "data-testid" "hud-room-qr"
                    , Attr.id roomQrButtonId
                    ]
                    (T.roomQrButton language)
                    qrIcon

            Nothing ->
                text ""
        , viewMusicButton language musicMuted actions.onToggleMusic
        , iconButton
            [ Events.onClick actions.onToggleMute
            , Attr.attribute "data-testid" "hud-mute"
            ]
            (T.muteLabel language audioMuted)
            (if audioMuted then
                FeatherIcons.volumeX

             else
                FeatherIcons.volume2
            )
        , button
            [ Attr.type_ "button"
            , Events.onClick actions.onToggleHelp
            , Attr.attribute "data-testid" "hud-help"
            , Attr.title (T.helpLabel language)
            , Attr.attribute "aria-label" (T.helpLabel language)
            , Attr.style "touch-action" "manipulation"
            , Attr.class "w-11 h-11 flex items-center justify-center rounded-full bg-slate-900/75 border border-white/15 text-white cursor-pointer hover:bg-slate-800 active:scale-95 transition-transform"
            ]
            [ XboxHints.hintOrIcon xboxConnected BtnStart (FeatherIcons.helpCircle |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]) ]
        ]


{-| A QR code in Feather's line style (Feather has no QR code icon): the
three finder squares with their centres, and a few data modules in the
fourth corner.
-}
qrIcon : FeatherIcons.Icon
qrIcon =
    FeatherIcons.customIcon
        [ Svg.rect [ SA.x "3", SA.y "3", SA.width "7", SA.height "7", SA.rx "1" ] []
        , Svg.rect [ SA.x "14", SA.y "3", SA.width "7", SA.height "7", SA.rx "1" ] []
        , Svg.rect [ SA.x "3", SA.y "14", SA.width "7", SA.height "7", SA.rx "1" ] []
        , Svg.line [ SA.x1 "6.5", SA.y1 "6.5", SA.x2 "6.51", SA.y2 "6.5" ] []
        , Svg.line [ SA.x1 "17.5", SA.y1 "6.5", SA.x2 "17.51", SA.y2 "6.5" ] []
        , Svg.line [ SA.x1 "6.5", SA.y1 "17.5", SA.x2 "6.51", SA.y2 "17.5" ] []
        , Svg.path [ SA.d "M14 14h3v3h-3z M21 14v.01 M14 21h.01 M17.5 17.5v3.5h3.5v-3.5" ] []
        ]


{-| The on-screen steering buttons show unless tilt steering is on (and
the phone has the sensor for it): phones always steer by tilt, and the
buttons are the fallback when the sensor is missing or permission is
refused.
-}
showSteerButtons : { available : Bool, enabled : Bool } -> Bool
showSteerButtons tilt =
    not (tilt.available && tilt.enabled)


{-| The coin counter at the top left: the coins won so far in a panel of its
own (`viewCoins`), the first thing in the top-left corner.
-}
viewCoinBadge : Language -> Int -> Html msg
viewCoinBadge language coins =
    div [ Attr.class (panel ++ " px-2 py-1 flex items-center") ]
        [ viewCoins language coins ]


{-| The coins won so far, the run's score (`Sails.Coins`): a gold 1x1
round plate seen from above, with its stud, and the count.
-}
viewCoins : Language -> Int -> Html msg
viewCoins language coins =
    div
        [ Attr.class "flex items-center gap-1"
        , Attr.attribute "data-testid" "coins"
        , Attr.attribute "role" "img"
        , Attr.title (T.coinsLabel language)
        , Attr.attribute "aria-label" (T.coinsLabel language ++ ": " ++ String.fromInt coins)
        ]
        [ coinIcon
        , span
            [ Attr.class "font-sans font-black tabular-nums inline-flex items-center"
            , Attr.style "line-height" "1"
            , Attr.style "text-box-trim" "trim-both"
            , Attr.style "text-box-edge" "cap alphabetic"
            , Attr.style "color" "#f5c542"
            , Attr.style "font-size" "1.05rem"
            , Attr.style "text-shadow" "0 1px 2px rgba(0, 0, 0, 0.6)"
            ]
            [ text (String.fromInt coins) ]
        ]


{-| A gold 1x1 round plate from above: the plate's rim and its stud.
-}
coinIcon : Html msg
coinIcon =
    span
        [ Attr.class "inline-flex items-center justify-center rounded-full"
        , Attr.attribute "aria-hidden" "true"
        , Attr.style "width" "1.1rem"
        , Attr.style "height" "1.1rem"
        , Attr.style "background" "radial-gradient(circle at 35% 30%, #ffe8a3, #d9a520 55%, #a8761a)"
        , Attr.style "border" "1px solid #7a5512"
        , Attr.style "box-shadow" "0 1px 2px rgba(0, 0, 0, 0.5)"
        ]
        [ span
            [ Attr.class "inline-block rounded-full"
            , Attr.style "width" "0.6rem"
            , Attr.style "height" "0.6rem"
            , Attr.style "background" "radial-gradient(circle at 35% 30%, #fff1c4, #e3b33a 60%, #b8861f)"
            , Attr.style "border" "1px solid rgba(122, 85, 18, 0.7)"
            ]
            []
        ]


holdEvents : msg -> msg -> List (Html.Attribute msg)
holdEvents press release =
    [ Events.preventDefaultOn "pointerdown" (Decode.succeed ( press, True ))
    , Events.on "pointerup" (Decode.succeed release)
    , Events.on "pointercancel" (Decode.succeed release)
    , Events.preventDefaultOn "touchstart" (Decode.succeed ( press, True ))
    , Events.on "touchend" (Decode.succeed release)
    , Events.on "touchcancel" (Decode.succeed release)
    , Events.preventDefaultOn "mousedown" (Decode.succeed ( press, True ))
    , Events.on "mouseup" (Decode.succeed release)
    , Events.preventDefaultOn "contextmenu" (Decode.succeed ( release, True ))
    ]


steerButton : Bool -> Language -> HudActions msg -> Side -> Html msg
steerButton xboxConnected language actions side =
    let
        ( label, icon, btn ) =
            case side of
                Left ->
                    ( T.steerLabel language True, FeatherIcons.chevronLeft, BtnLS )

                Right ->
                    ( T.steerLabel language False, FeatherIcons.chevronRight, BtnDPadLR )
    in
    button
        ([ Attr.type_ "button"
         , Attr.title label
         , Attr.attribute "aria-label" label
         , Attr.attribute "data-steer"
            (case side of
                Left ->
                    "left"

                Right ->
                    "right"
            )
         , Attr.attribute "data-no-click-sfx" ""
         , Attr.style "touch-action" "none"
         , Attr.style "-webkit-user-select" "none"
         , Attr.style "user-select" "none"
         , Attr.class "w-[72px] h-[72px] flex items-center justify-center rounded-2xl bg-slate-900/80 border-2 border-white/20 active:bg-sky-600 active:border-sky-300 text-white shadow-xl pointer-events-auto cursor-pointer"
         ]
            ++ holdEvents (actions.onSteer side True) (actions.onSteer side False)
        )
        [ XboxHints.largeHintOrIcon xboxConnected btn (icon |> FeatherIcons.withSize 40 |> FeatherIcons.toHtml []) ]


{-| Anchor button for dropping and raising anchor: bottom right on a computer,
bottom left on a phone (`pointer-coarse`, where the fire button takes the
bottom right). Pulses with bright yellow ring when inside harbour mooring zone.
Icon only: its title and aria-label name the action, "Drop anchor" or, at
anchor, "Weigh anchor".
-}
anchorButton :
    { a
        | canAnchor : Bool
        , isAnchored : Bool
        , language : Language
        , xboxConnected : Bool
        , actions : HudActions msg
    }
    -> Html msg
anchorButton { canAnchor, isAnchored, language, xboxConnected, actions } =
    let
        label =
            if isAnchored then
                T.weighAnchor language

            else
                T.dropAnchor language
    in
    button
        [ Attr.type_ "button"
        , Events.onClick actions.onDropAnchor
        , Attr.title label
        , Attr.attribute "aria-label" label
        , Attr.attribute "data-testid" "drop-anchor"
        , Attr.attribute "data-no-click-sfx" ""
        , Attr.style "touch-action" "manipulation"
        , Attr.style "-webkit-user-select" "none"
        , Attr.style "user-select" "none"
        , Attr.class
            ("w-16 h-16 flex items-center justify-center rounded-2xl border-2 font-black shadow-xl transition-transform active:scale-95 pointer-events-auto cursor-pointer "
                ++ (if isAnchored then
                        "bg-amber-500 text-white border-amber-300 shadow-amber-500/40 ring-4 ring-amber-400/50"

                    else if canAnchor then
                        "bg-brand-yellow text-brand border-brand-yellow ring-4 ring-brand-yellow/60 scale-105"

                    else
                        "bg-slate-900/80 border-white/20 text-white active:bg-slate-800"
                   )
            )
        ]
        [ XboxHints.largeHintOrIcon xboxConnected
            BtnB
            (FeatherIcons.anchor
                |> FeatherIcons.withSize 32
                |> FeatherIcons.toHtml []
            )
        ]


{-| The exit button ("back to boats"): the anchor's size, beside the anchor,
on the side towards the centre. Left of the anchor on a computer (`order-first`),
right of it on a phone (`pointer-coarse:order-none`, its place in the row).
-}
exitButton : { a | language : Language, xboxConnected : Bool, actions : HudActions msg } -> Html msg
exitButton { language, xboxConnected, actions } =
    button
        [ Attr.type_ "button"
        , Events.onClick actions.onExit
        , Attr.title (T.backToBoats language)
        , Attr.attribute "aria-label" (T.backToBoats language)
        , Attr.attribute "data-testid" "exit-button"
        , Attr.style "touch-action" "manipulation"
        , Attr.style "-webkit-user-select" "none"
        , Attr.style "user-select" "none"
        , Attr.class "order-first pointer-coarse:order-none w-16 h-16 flex items-center justify-center rounded-2xl border-2 shadow-xl transition-transform active:scale-95 pointer-events-auto cursor-pointer bg-slate-900/80 border-white/20 text-white active:bg-slate-800"
        ]
        [ XboxHints.largeHintOrIcon xboxConnected BtnView (FeatherIcons.logOut |> FeatherIcons.withSize 32 |> FeatherIcons.toHtml []) ]


{-| The "Land party" button, stacked above the anchor button while the
party may go ashore (`canLand`): it sends the party to the nearest island.
Icon only (a flag), as wide as the anchor button under it; "Land party" is
its aria-label, and its title says what going ashore is for.
-}
landPartyButton : { a | language : Language, xboxConnected : Bool, actions : HudActions msg } -> Html msg
landPartyButton { language, xboxConnected, actions } =
    button
        [ Attr.type_ "button"
        , Events.onClick actions.onLandParty
        , Attr.title (T.landPartyHint language)
        , Attr.attribute "aria-label" (T.landPartyButton language)
        , Attr.attribute "data-testid" "land-party-button"
        , Attr.style "touch-action" "manipulation"
        , Attr.style "-webkit-user-select" "none"
        , Attr.style "user-select" "none"
        , Attr.class "w-16 h-16 flex items-center justify-center rounded-2xl border-2 shadow-xl transition-transform active:scale-95 pointer-events-auto cursor-pointer bg-sky-600/90 border-sky-300 text-white"
        ]
        [ XboxHints.largeHintOrIcon xboxConnected BtnY (FeatherIcons.flag |> FeatherIcons.withSize 32 |> FeatherIcons.toHtml []) ]


{-| The "Return to ship" button, in the anchor button's place while the land
party is ashore (the anchor cannot be weighed meanwhile). Icon only, in the
anchor button's size; "Return to ship" is its title and aria-label.
-}
returnToShipButton : { a | language : Language, xboxConnected : Bool, actions : HudActions msg } -> Html msg
returnToShipButton { language, xboxConnected, actions } =
    button
        [ Attr.type_ "button"
        , Events.onClick actions.onReturnToShip
        , Attr.title (T.returnToShipButton language)
        , Attr.attribute "aria-label" (T.returnToShipButton language)
        , Attr.attribute "data-testid" "return-ship-button"
        , Attr.style "touch-action" "manipulation"
        , Attr.style "-webkit-user-select" "none"
        , Attr.style "user-select" "none"
        , Attr.class "w-16 h-16 flex items-center justify-center rounded-2xl border-2 shadow-xl transition-transform active:scale-95 pointer-events-auto cursor-pointer bg-amber-500 text-white border-amber-300"
        ]
        [ XboxHints.largeHintOrIcon xboxConnected BtnY (FeatherIcons.cornerDownLeft |> FeatherIcons.withSize 32 |> FeatherIcons.toHtml []) ]


{-| The fire button's place while the land party is ashore: the "Walk"
button, held to walk the party forward (`onWalk True` on press, `onWalk
False` on release, as the steering buttons). Phones only (`pointer-coarse`),
as the fire button: a keyboard walks with W / S or Up / Down. Icon only, in
the fire button's size; "Walk" is its title and aria-label.
-}
walkButton : { a | language : Language, xboxConnected : Bool, actions : HudActions msg } -> Html msg
walkButton { language, xboxConnected, actions } =
    button
        ([ Attr.type_ "button"
         , Attr.title (T.walkButton language)
         , Attr.attribute "aria-label" (T.walkButton language)
         , Attr.attribute "data-testid" "walk-button"
         , Attr.attribute "data-no-click-sfx" ""
         , Attr.style "touch-action" "none"
         , Attr.style "-webkit-user-select" "none"
         , Attr.style "user-select" "none"
         , Attr.class
            ((if xboxConnected then
                "flex"

              else
                "hidden pointer-coarse:flex"
             )
                ++ " w-20 h-20 items-center justify-center rounded-2xl border-2 shadow-xl pointer-events-auto cursor-pointer bg-sky-600/90 border-sky-300 text-white active:bg-sky-500"
            )
         ]
            ++ holdEvents (actions.onWalk True) (actions.onWalk False)
        )
        [ XboxHints.largeHintOrIcon xboxConnected BtnLS (FeatherIcons.navigation |> FeatherIcons.withSize 32 |> FeatherIcons.toHtml []) ]


{-| Fire button for phones and Xbox hints, bottom right.
-}
fireButton :
    { a
        | cannonReady : Bool
        , language : Language
        , xboxConnected : Bool
        , actions : HudActions msg
    }
    -> Html msg
fireButton { cannonReady, language, xboxConnected, actions } =
    button
        [ Attr.type_ "button"
        , Attr.title (T.fireTitle language)
        , Attr.attribute "aria-label" (T.fireTitle language)
        , Attr.attribute "data-testid" "fire-button"
        , Attr.attribute "data-no-click-sfx" ""
        , Attr.style "touch-action" "none"
        , Attr.style "-webkit-user-select" "none"
        , Attr.style "user-select" "none"
        , Events.on "pointerdown" (Decode.succeed actions.onFire)
        , Attr.class
            ((if xboxConnected then
                "flex"

              else
                "hidden pointer-coarse:flex"
             )
                ++ " w-20 h-20 items-center justify-center rounded-2xl border-2 shadow-xl transition-transform active:scale-95 pointer-events-auto cursor-pointer "
                ++ (if cannonReady then
                        "bg-brand-red/90 border-brand-red/60 text-white ring-4 ring-brand-red/40"

                    else
                        "bg-slate-800/80 border-slate-600 text-slate-400"
                   )
            )
        ]
        [ XboxHints.largeHintOrIcon xboxConnected
            BtnRT
            ((if cannonReady then
                FeatherIcons.crosshair

              else
                FeatherIcons.clock
             )
                |> FeatherIcons.withSize 32
                |> FeatherIcons.toHtml []
            )
        ]


{-| Graphic icon keybinding help modal toggled by ? or H or the top-right button.

The backdrop (`help-backdrop`) is the panel's sibling, not its parent: a tap
on the backdrop closes the help, a tap inside the panel (`help-panel`) does
not, as only the panel's own close button does.

-}
viewHelpModal : Bool -> Language -> Bool -> Bool -> msg -> Html msg
viewHelpModal xboxConnected language isMobile isOpen onClose =
    if isOpen then
        let
            desktopRows =
                if isMobile then
                    []

                else
                    [ div [ Attr.class "grid grid-cols-2 gap-3 text-sm font-semibold" ]
                        [ div [ Attr.class "flex items-center justify-between gap-2 p-3 rounded-2xl bg-white/5 border border-white/10" ]
                            [ XboxHints.smallHintOrIcon xboxConnected BtnLS (span [ Attr.class "px-2 py-1 rounded-lg bg-white/15 font-mono text-xs font-bold" ] [ text "A / D · ← / →" ])
                            , FeatherIcons.navigation |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml (SA.class "text-sky-300 shrink-0" :: iconLabel (T.steerLabel language True ++ " / " ++ T.steerLabel language False))
                            ]
                        , div [ Attr.class "flex items-center justify-between gap-2 p-3 rounded-2xl bg-white/5 border border-white/10" ]
                            [ if xboxConnected then
                                div [ Attr.class "flex items-center gap-1" ]
                                    [ XboxHints.smallHintOrIcon True BtnLB (text "")
                                    , XboxHints.smallHintOrIcon True BtnRB (text "")
                                    ]

                              else
                                span [ Attr.class "px-2 py-1 rounded-lg bg-white/15 font-mono text-xs font-bold" ] [ text "Q / E · W / S" ]
                            , FeatherIcons.wind |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml (SA.class "text-sky-300 shrink-0" :: iconLabel (T.sailStatusLabel language))
                            ]
                        , div [ Attr.class "flex items-center justify-between gap-2 p-3 rounded-2xl bg-white/5 border border-white/10" ]
                            [ XboxHints.smallHintOrIcon xboxConnected BtnB (span [ Attr.class "px-2 py-1 rounded-lg bg-white/15 font-mono text-xs font-bold" ] [ text "Space / B" ])
                            , FeatherIcons.anchor |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml (SA.class "text-amber-300 shrink-0" :: iconLabel (T.dropAnchor language ++ " / " ++ T.weighAnchor language))
                            ]
                        , div [ Attr.class "flex items-center justify-between gap-2 p-3 rounded-2xl bg-white/5 border border-white/10" ]
                            [ XboxHints.smallHintOrIcon xboxConnected BtnRT (span [ Attr.class "px-2 py-1 rounded-lg bg-white/15 font-mono text-xs font-bold" ] [ text (T.cannonKeyBadge language) ])
                            , FeatherIcons.crosshair |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml (SA.class "text-red-400 shrink-0" :: iconLabel (T.fireTitle language))
                            ]
                        ]
                    , div
                        [ Attr.class "flex items-center gap-2 text-xs text-slate-300 bg-white/5 p-3 rounded-xl border border-white/10"
                        , Attr.attribute "data-testid" "help-walk-keys"
                        ]
                        [ FeatherIcons.flag |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [ SA.class "text-sky-300 shrink-0", Attr.attribute "aria-hidden" "true" ]
                        , span [] [ text (T.walkKeysHelp language) ]
                        ]
                    ]

            mobileRows =
                if isMobile then
                    [ div
                        [ Attr.class "flex items-center gap-2 text-xs text-slate-300 bg-white/5 p-3 rounded-xl border border-white/10"
                        , Attr.attribute "data-testid" "help-tilt-sail"
                        ]
                        [ FeatherIcons.wind |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [ SA.class "text-sky-300 shrink-0", Attr.attribute "aria-hidden" "true" ]
                        , span [] [ text (T.tiltSailHelp language) ]
                        ]
                    , div
                        [ Attr.class "flex items-center gap-2 text-xs text-slate-300 bg-white/5 p-3 rounded-xl border border-white/10"
                        , Attr.attribute "data-testid" "help-tilt-steer"
                        ]
                        [ FeatherIcons.anchor |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [ SA.class "text-amber-300 shrink-0", Attr.attribute "aria-hidden" "true" ]
                        , span []
                            [ text
                                (case language of
                                    Fi ->
                                        "Ankkuri: napauta ankkurinappia. Tykit: napauta tykkinappia tai laivan tykkiä. Maissa: pidä ”Kävele”-nappia pohjassa."

                                    En ->
                                        "Anchor: tap the anchor button. Cannons: tap the fire button or a cannon on the ship. Ashore: hold the Walk button."
                                )
                            ]
                        ]
                    ]

                else
                    []

            extraDesktopRows =
                if isMobile then
                    []

                else
                    [ div
                        [ Attr.class "flex items-center gap-2 text-xs text-slate-300 bg-white/5 p-3 rounded-xl border border-white/10"
                        , Attr.attribute "data-testid" "help-extra-keys"
                        ]
                        [ FeatherIcons.sliders |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [ SA.class "text-slate-300 shrink-0", Attr.attribute "aria-hidden" "true" ]
                        , span [] [ text (T.extraKeysHelp language) ]
                        ]
                    ]
        in
        div
            [ Attr.class "absolute inset-0 z-50 flex items-center justify-center pointer-events-auto p-2 sm:p-4"
            ]
            [ div
                [ Attr.class "absolute inset-0 bg-black/75"
                , Attr.attribute "data-testid" "help-backdrop"
                , Attr.attribute "aria-hidden" "true"
                , Events.onClick onClose
                ]
                []
            , div
                [ Attr.class "relative max-w-xl w-full max-h-full overflow-y-auto bg-slate-900/95 border border-white/15 rounded-3xl p-4 sm:p-6 shadow-2xl text-white flex flex-col gap-3 sm:gap-4 focus:outline-none"
                , Attr.attribute "data-testid" "help-panel"
                , Attr.id helpDialogId
                , Attr.attribute "role" "dialog"
                , Attr.attribute "aria-modal" "true"
                , Attr.attribute "aria-labelledby" "hud-help-title"
                , Attr.tabindex -1
                , Attr.style "box-shadow" "0 25px 50px -12px rgba(0, 0, 0, 0.7)"
                ]
                ([ div [ Attr.class "flex items-center justify-between border-b border-white/10 pb-3" ]
                    [ span [ Attr.class "text-lg font-black tracking-wide flex items-center gap-2", Attr.id "hud-help-title" ]
                        [ FeatherIcons.compass |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]
                        , text (T.controlsTitle language)
                        ]
                    , button
                        [ Attr.type_ "button"
                        , Attr.class "w-11 h-11 rounded-full bg-white/10 flex items-center justify-center active:bg-white/20"
                        , Attr.attribute "data-testid" "help-close"
                        , Attr.title (T.closeDialog language)
                        , Attr.attribute "aria-label" (T.closeDialog language)
                        , Events.onClick onClose
                        ]
                        [ XboxHints.smallHintOrIcon xboxConnected BtnB (FeatherIcons.x |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]) ]
                    ]
                 ]
                    ++ desktopRows
                    ++ mobileRows
                    ++ [ div
                            [ Attr.class "flex items-center gap-2 text-xs text-slate-300 bg-white/5 p-3 rounded-xl border border-white/10"
                            , Attr.attribute "data-testid" "help-land-party"
                            ]
                            [ XboxHints.smallHintOrIcon xboxConnected BtnY (FeatherIcons.cornerDownLeft |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [ SA.class "text-amber-300 shrink-0", Attr.attribute "aria-hidden" "true" ])
                            , span []
                                [ text
                                    (if isMobile then
                                        case language of
                                            Fi ->
                                                "Ankkurissa saaren vieressä: napauta ”" ++ T.landPartyButton language ++ "” / ”" ++ T.returnToShipButton language ++ "”"

                                            En ->
                                                "At anchor beside an island: tap " ++ T.landPartyButton language ++ " / " ++ T.returnToShipButton language

                                     else
                                        T.landPartyHelp language
                                    )
                                ]
                            ]
                       , div
                            [ Attr.class "flex items-center gap-2 text-xs text-slate-300 bg-white/5 p-3 rounded-xl border border-white/10"
                            , Attr.attribute "data-testid" "help-harbour-trade"
                            ]
                            [ XboxHints.smallHintOrIcon xboxConnected BtnA (FeatherIcons.shoppingBag |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [ SA.class "text-emerald-300 shrink-0", Attr.attribute "aria-hidden" "true" ])
                            , span []
                                [ text
                                    (if isMobile then
                                        case language of
                                            Fi ->
                                                "Satamassa ankkurissa: napauta ”Käy kauppaa”, ”OK” vahvistaa ehdotetun kaupan"

                                            En ->
                                                "Anchored at a harbour: tap Trade to open the market, OK for the suggested trade"

                                     else
                                        T.harbourTradeHelp language
                                    )
                                ]
                            ]
                       , div
                            [ Attr.class "flex items-center gap-2 text-xs text-slate-300 bg-white/5 p-3 rounded-xl border border-white/10"
                            , Attr.attribute "data-testid" "help-plot-build"
                            ]
                            [ XboxHints.smallHintOrIcon xboxConnected BtnA (FeatherIcons.home |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [ SA.class "text-amber-300 shrink-0", Attr.attribute "aria-hidden" "true" ])
                            , span []
                                [ text
                                    (if isMobile then
                                        case language of
                                            Fi ->
                                                "Maissa tontilla: kävele tontin luo ja napauta ”Rakenna” (1 kolikko = 1 palikka)"

                                            En ->
                                                "Ashore at a plot: walk to the plot and tap Build (1 coin = 1 brick)"

                                     else
                                        T.plotBuildHelp language
                                    )
                                ]
                            ]
                       , div
                            [ Attr.class "flex items-center gap-2 text-xs text-slate-300 bg-white/5 p-3 rounded-xl border border-white/10"
                            , Attr.attribute "data-testid" "help-gamepad"
                            ]
                            [ XboxHints.smallHintOrIcon xboxConnected BtnStart (FeatherIcons.sliders |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [ SA.class "text-sky-300 shrink-0", Attr.attribute "aria-hidden" "true" ])
                            , span [] [ text (T.gamepadHelp language) ]
                            ]
                       ]
                    ++ extraDesktopRows
                )
            ]

    else
        text ""


{-| The room QR dialog, opened by the room game HUD's QR button: the QR code
of the room link (`Sails.QrShare.qrCode`, drawn with `QRCode.toSvg` on white
as the ship editor's share dialog draws a build's) with the readable room code
printed large under it, and a copy-link button. As in the help modal, the
backdrop (`room-qr-backdrop`) is the panel's sibling: a tap on it closes the
dialog, a tap inside the panel (`room-qr-panel`) does not, as only the
panel's close button (`room-qr-close`) does. The panel scrolls when it is
taller than the screen, and its QR code is smaller in landscape, so a
landscape phone keeps the title row, the close and the copy button on
screen. A room link too long for a QR code (it never is) shows only the
code.
-}
viewRoomQrModal : Language -> RoomShare msg -> Html msg
viewRoomQrModal language room =
    if room.showQr then
        div
            [ Attr.class "absolute inset-0 z-50 flex items-center justify-center pointer-events-auto p-4"
            , Attr.attribute "data-testid" "room-qr-modal"
            ]
            [ div
                [ Attr.class "absolute inset-0 bg-black/75"
                , Attr.attribute "data-testid" "room-qr-backdrop"
                , Attr.attribute "aria-hidden" "true"
                , Events.onClick room.onToggleQr
                ]
                []
            , div
                [ Attr.class "relative max-w-sm w-full max-h-full overflow-y-auto bg-slate-900/95 border border-white/15 rounded-3xl p-5 shadow-2xl text-white flex flex-col items-center gap-3 focus:outline-none"
                , Attr.attribute "data-testid" "room-qr-panel"
                , Attr.id roomQrDialogId
                , Attr.attribute "role" "dialog"
                , Attr.attribute "aria-modal" "true"
                , Attr.attribute "aria-label" (T.roomQrTitle language)
                , Attr.tabindex -1
                , Attr.style "box-shadow" "0 25px 50px -12px rgba(0, 0, 0, 0.7)"
                ]
                [ div [ Attr.class "w-full flex items-center justify-between border-b border-white/10 pb-3" ]
                    [ span [ Attr.class "text-lg font-black tracking-wide flex items-center gap-2" ]
                        [ qrIcon |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]
                        , text (T.roomQrTitle language)
                        ]
                    , button
                        [ Attr.type_ "button"
                        , Attr.class "w-11 h-11 rounded-full bg-white/10 flex items-center justify-center active:bg-white/20"
                        , Attr.attribute "data-testid" "room-qr-close"
                        , Attr.title (T.closeDialog language)
                        , Attr.attribute "aria-label" (T.closeDialog language)
                        , Events.onClick room.onToggleQr
                        ]
                        [ FeatherIcons.x |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ] ]
                    ]
                , case QrShare.qrCode room.link of
                    QrShare.QrReady qr ->
                        div
                            [ Attr.attribute "data-testid" "room-qr-code"
                            , Attr.attribute "role" "img"
                            , Attr.attribute "aria-label" (T.roomQrTitle language ++ ": " ++ room.code)

                            -- Smaller on a landscape phone, so the whole panel
                            -- fits the short screen.
                            , Attr.class "shrink-0 w-[min(260px,70vw,50vh)] landscape:w-[min(260px,70vw,30vh)]"
                            , Attr.style "aspect-ratio" "1 / 1"
                            , Attr.style "box-sizing" "border-box"
                            , Attr.style "padding" "8px"
                            , Attr.style "border-radius" "12px"
                            , Attr.style "background" "#ffffff"
                            ]
                            [ QRCode.toSvg [ SA.width "100%", SA.height "100%" ] qr ]

                    QrShare.TooLong _ ->
                        text ""
                , span [ Attr.class "text-xs text-slate-300 text-center" ] [ text (T.roomQrCaption language) ]
                , span
                    [ Attr.class "font-mono font-black text-4xl tracking-widest text-sky-300 select-all"
                    , Attr.attribute "data-testid" "room-qr-room-code"
                    ]
                    [ text room.code ]
                , button
                    [ Attr.type_ "button"
                    , Events.onClick room.onCopyLink
                    , Attr.attribute "data-testid" "room-qr-copy"
                    , Attr.class "flex items-center gap-2 text-sm font-bold px-4 h-11 rounded-xl bg-slate-800 active:bg-slate-700 text-slate-200 border border-white/10"
                    ]
                    [ FeatherIcons.share2 |> FeatherIcons.withSize 16 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]
                    , text (T.copyRoomLink language)
                    ]
                ]
            ]

    else
        text ""


{-| Id of the controls help dialog's panel, focused as it opens.
-}
helpDialogId : String
helpDialogId =
    "hud-help-dialog"


{-| Id of the room QR dialog's panel, focused as it opens.
-}
roomQrDialogId : String
roomQrDialogId =
    "hud-room-qr-dialog"


{-| Id of the HUD's room QR button, focused again as its dialog closes.
-}
roomQrButtonId : String
roomQrButtonId =
    "hud-room-qr-button"


{-| A text alternative for an icon that carries meaning on its own (the
help's key rows): an image with that name.
-}
iconLabel : String -> List (Html.Attribute msg)
iconLabel label =
    [ Attr.attribute "role" "img", Attr.attribute "aria-label" label ]


{-| The toast in the middle of the screen. Its region stays in the page
(empty without a toast) as a polite live region, so screen readers announce
each toast as it appears.
-}
viewToast : Language -> Maybe Toast -> Html msg
viewToast language toast =
    div
        [ Attr.class "absolute left-0 right-0 top-[38%] flex justify-center"
        , Attr.attribute "role" "status"
        , Attr.attribute "aria-live" "polite"
        ]
        [ case toast of
            Just msg ->
                Toast.view language msg

            Nothing ->
                text ""
        ]


{-| ID of the Sail Again button inside `viewWrecked`, focused when shipwrecked.
-}
wreckedSailAgainId : String
wreckedSailAgainId =
    "wrecked-sail-again"


{-| The boat broke up: the run is lost. Sail again or pick another boat.
-}
viewWrecked : Language -> { onRestart : msg, onExit : msg } -> Html msg
viewWrecked =
    viewWreckedWith False


{-| Same as `viewWrecked`, adding Xbox button badges when a controller is
connected.
-}
viewWreckedWith : Bool -> Language -> { onRestart : msg, onExit : msg } -> Html msg
viewWreckedWith xboxConnected language actions =
    div
        [ Attr.class "absolute inset-0 z-30 flex items-center justify-center bg-slate-950/45 pointer-events-auto select-none"
        , Attr.attribute "data-testid" "wrecked"
        , Attr.attribute "role" "alertdialog"
        , Attr.attribute "aria-modal" "true"
        , Attr.attribute "aria-label" (T.shipwrecked language)
        ]
        [ div [ Attr.class (panel ++ " mx-4 px-5 py-4 flex flex-col items-center gap-3 text-center text-white max-w-sm") ]
            [ span [ Attr.class "text-3xl font-black text-rose-300" ] [ text (T.shipwrecked language) ]
            , span [ Attr.class "text-sm font-bold text-slate-200" ]
                [ text (T.shipwreckedText language) ]
            , div [ Attr.class "flex gap-2" ]
                [ button
                    [ Attr.type_ "button"
                    , Attr.id wreckedSailAgainId
                    , Events.onClick actions.onRestart
                    , Attr.class "px-4 h-11 rounded-xl bg-brand-yellow text-brand font-black inline-flex items-center gap-2"
                    ]
                    (if xboxConnected then
                        [ XboxHints.badgeSmall BtnA, text (T.sailAgain language) ]

                     else
                        [ text (T.sailAgain language) ]
                    )
                , button
                    [ Attr.type_ "button"
                    , Events.onClick actions.onExit
                    , Attr.class "px-4 h-11 rounded-xl bg-slate-800 border border-white/10 text-white font-bold inline-flex items-center gap-2"
                    ]
                    (if xboxConnected then
                        [ XboxHints.badgeSmall BtnB, text (T.backToBoats language) ]

                     else
                        [ text (T.backToBoats language) ]
                    )
                ]
            ]
        ]


viewSteerButtons : Bool -> Language -> HudActions msg -> Html msg
viewSteerButtons xboxConnected language actions =
    div [ Attr.class "flex gap-3" ]
        [ steerButton xboxConnected language actions Left
        , steerButton xboxConnected language actions Right
        ]


tradeButton : { a | language : Language, xboxConnected : Bool, actions : HudActions msg, tradeModal : Maybe TradeModalView } -> Html msg
tradeButton { language, xboxConnected, actions, tradeModal } =
    button
        [ Attr.type_ "button"
        , Events.onClick actions.onOpenTrade
        , Attr.title (T.tradeButton language)
        , Attr.attribute "aria-label" (T.tradeButton language)
        , Attr.attribute "data-testid" "trade-button"
        , Attr.style "touch-action" "manipulation"
        , Attr.style "-webkit-user-select" "none"
        , Attr.style "user-select" "none"
        , Attr.class "w-16 h-16 flex items-center justify-center rounded-2xl border-2 shadow-xl transition-transform active:scale-95 pointer-events-auto cursor-pointer bg-amber-500 border-amber-300 text-slate-950"
        ]
        (if xboxConnected then
            [ XboxHints.badgeLarge BtnA ]

         else
            case Maybe.map .defaultOffer tradeModal of
                Just (Sell good _) ->
                    [ div [ Attr.class "relative flex items-center justify-center" ]
                        [ goodIcon good |> FeatherIcons.withSize 28 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]
                        , div [ Attr.class "absolute -bottom-1.5 -right-2" ] [ coinBadgeIcon ]
                        ]
                    ]

                Just (Buy good _) ->
                    [ div [ Attr.class "relative flex items-center justify-center" ]
                        [ goodIcon good |> FeatherIcons.withSize 28 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]
                        , div [ Attr.class "absolute -bottom-1.5 -right-2" ] [ coinBadgeIcon ]
                        ]
                    ]

                _ ->
                    [ FeatherIcons.shoppingBag |> FeatherIcons.withSize 30 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ] ]
        )


buildPlotButton : Bool -> Language -> Bool -> msg -> Html msg
buildPlotButton xboxConnected language isBuilt onBuildPlot =
    button
        [ Attr.type_ "button"
        , Events.onClick onBuildPlot
        , Attr.title (T.buildPlotButton language isBuilt)
        , Attr.attribute "aria-label" (T.buildPlotButton language isBuilt)
        , Attr.attribute "data-testid" "build-plot-button"
        , Attr.style "touch-action" "manipulation"
        , Attr.style "-webkit-user-select" "none"
        , Attr.style "user-select" "none"
        , Attr.class "w-16 h-16 flex items-center justify-center rounded-2xl border-2 shadow-xl transition-transform active:scale-95 pointer-events-auto cursor-pointer bg-emerald-500 border-emerald-300 text-slate-950"
        ]
        [ XboxHints.largeHintOrIcon xboxConnected BtnA (FeatherIcons.home |> FeatherIcons.withSize 30 |> FeatherIcons.toHtml []) ]


goodIcon : Good -> FeatherIcons.Icon
goodIcon good =
    case good of
        Timber ->
            -- Log / plank
            FeatherIcons.customIcon
                [ Svg.rect [ SA.x "3", SA.y "7", SA.width "18", SA.height "10", SA.rx "3" ] []
                , Svg.circle [ SA.cx "7", SA.cy "12", SA.r "1.5" ] []
                , Svg.line [ SA.x1 "11", SA.y1 "10", SA.x2 "18", SA.y2 "10" ] []
                , Svg.line [ SA.x1 "11", SA.y1 "14", SA.x2 "17", SA.y2 "14" ] []
                ]

        Spice ->
            -- Spice jar / sack
            FeatherIcons.customIcon
                [ Svg.path [ SA.d "M8 4h8l-1 3h-6z" ] []
                , Svg.path [ SA.d "M6 10c0-2 2-3 6-3s6 1 6 3v7a3 3 0 0 1-3 3H9a3 3 0 0 1-3-3z" ] []
                , Svg.line [ SA.x1 "9", SA.y1 "13", SA.x2 "15", SA.y2 "13" ] []
                ]

        Fish ->
            -- Fish
            FeatherIcons.customIcon
                [ Svg.path [ SA.d "M2 12s4-5 10-5c4 0 7 3 8 5-1 2-4 5-8 5-6 0-10-5-10-5z" ] []
                , Svg.path [ SA.d "M20 12l2-3v6z" ] []
                , Svg.circle [ SA.cx "7", SA.cy "11", SA.r "1" ] []
                ]

        Stone ->
            -- Brick / stone block
            FeatherIcons.customIcon
                [ Svg.polygon [ SA.points "12 3 21 8 21 16 12 21 3 16 3 8" ] []
                , Svg.line [ SA.x1 "12", SA.y1 "12", SA.x2 "21", SA.y2 "8" ] []
                , Svg.line [ SA.x1 "12", SA.y1 "12", SA.x2 "3", SA.y2 "8" ] []
                , Svg.line [ SA.x1 "12", SA.y1 "12", SA.x2 "12", SA.y2 "21" ] []
                ]


coinBadgeIcon : Html msg
coinBadgeIcon =
    Svg.svg
        [ SA.viewBox "0 0 24 24"
        , SA.width "16"
        , SA.height "16"
        , SA.fill "none"
        , Attr.attribute "aria-hidden" "true"
        ]
        [ Svg.circle [ SA.cx "12", SA.cy "12", SA.r "9", SA.fill "#fbbf24", SA.stroke "#f59e0b", SA.strokeWidth "2" ] []
        , Svg.circle [ SA.cx "12", SA.cy "12", SA.r "5", SA.stroke "#92400e", SA.strokeWidth "1.5" ] []
        ]


goodColorClass : Good -> String
goodColorClass good =
    case good of
        Timber ->
            "bg-amber-500/20 text-amber-300"

        Spice ->
            "bg-rose-500/20 text-rose-300"

        Fish ->
            "bg-sky-500/20 text-sky-300"

        Stone ->
            "bg-slate-400/20 text-slate-200"


viewTradeModal : Bool -> Int -> Language -> HudActions msg -> Maybe TradeModalView -> Html msg
viewTradeModal xboxConnected tradeCursor language actions maybeModal =
    case maybeModal of
        Nothing ->
            text ""

        Just modal ->
            let
                usedSlots =
                    Trading.totalCargo modal.trading

                cargoSlots =
                    Trading.allGoods
                        |> List.concatMap (\g -> List.repeat (Trading.countOf g modal.trading) (Just g))
                        |> (\filled -> filled ++ List.repeat (max 0 (Trading.capacity - List.length filled)) Nothing)
            in
            div
                [ Attr.class "absolute inset-0 z-50 flex items-center justify-center pointer-events-auto p-2 sm:p-4"
                , Attr.attribute "data-testid" "trade-modal"
                ]
                [ div
                    [ Attr.class "absolute inset-0 bg-black/75"
                    , Attr.attribute "data-testid" "trade-backdrop"
                    , Attr.attribute "aria-hidden" "true"
                    , Events.onClick actions.onCloseTrade
                    ]
                    []
                , div
                    [ Attr.class "relative max-w-md w-full bg-slate-900/95 border border-white/15 rounded-3xl p-3 sm:p-4 shadow-2xl text-white flex flex-col gap-2.5"
                    , Attr.attribute "data-testid" "trade-panel"
                    , Attr.attribute "role" "dialog"
                    , Attr.attribute "aria-modal" "true"
                    , Attr.attribute "aria-label" (T.tradeTitle language)
                    ]
                    [ div [ Attr.class "flex items-center justify-between gap-2 border-b border-white/10 pb-2" ]
                        [ div
                            [ Attr.class "flex items-center gap-1.5 px-2.5 py-1 rounded-full bg-amber-500/20 border border-amber-400/30 text-amber-200 font-black text-sm shrink-0"
                            , Attr.attribute "data-testid" "trade-coins"
                            ]
                            [ coinBadgeIcon
                            , text (String.fromInt modal.coins)
                            ]
                        , div
                            [ Attr.class "flex items-center gap-1.5 px-2 py-1 rounded-xl bg-white/5 border border-white/10"
                            , Attr.attribute "data-testid" "trade-cargo"
                            , Attr.title (T.tradeCargoLabel language ++ " " ++ String.fromInt usedSlots ++ "/" ++ String.fromInt Trading.capacity)
                            , Attr.attribute "aria-label" (T.tradeCargoLabel language ++ " " ++ String.fromInt usedSlots ++ "/" ++ String.fromInt Trading.capacity)
                            ]
                            [ FeatherIcons.shoppingBag |> FeatherIcons.withSize 16 |> FeatherIcons.toHtml [ SA.class "text-amber-300 shrink-0", Attr.attribute "aria-hidden" "true" ]
                            , div [ Attr.class "flex items-center gap-1" ]
                                (List.map
                                    (\slot ->
                                        case slot of
                                            Just good ->
                                                div
                                                    [ Attr.class "w-6 h-6 sm:w-7 sm:h-7 rounded-md bg-amber-500/20 border border-amber-300/40 flex items-center justify-center text-amber-200"
                                                    , Attr.title (T.goodName language good)
                                                    ]
                                                    [ goodIcon good |> FeatherIcons.withSize 14 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ] ]

                                            Nothing ->
                                                div [ Attr.class "w-6 h-6 sm:w-7 sm:h-7 rounded-md bg-white/5 border border-white/10" ] []
                                    )
                                    cargoSlots
                                )
                            ]
                        , button
                            [ Attr.type_ "button"
                            , Attr.class "w-9 h-9 rounded-full bg-white/10 flex items-center justify-center active:bg-white/20 cursor-pointer shrink-0"
                            , Attr.attribute "data-testid" "trade-close"
                            , Attr.title (T.closeDialog language)
                            , Attr.attribute "aria-label" (T.closeDialog language)
                            , Events.onClick actions.onCloseTrade
                            ]
                            [ XboxHints.smallHintOrIcon xboxConnected BtnB (FeatherIcons.x |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]) ]
                        ]
                    , div [ Attr.class "grid grid-cols-2 gap-2" ]
                        (List.indexedMap (\idx quote -> viewTradeTile xboxConnected (idx == tradeCursor) language actions modal quote) modal.market.quotes)
                    , button
                        [ Attr.type_ "button"
                        , Attr.attribute "data-testid" "trade-ok"
                        , Attr.title (T.tradeOkButton language)
                        , Attr.attribute "aria-label" (T.tradeOkButton language)
                        , Events.onClick actions.onConfirmDefaultTrade
                        , Attr.class "w-full h-11 rounded-2xl bg-emerald-500 active:bg-emerald-400 text-slate-950 font-black text-base flex items-center justify-center gap-2 shadow-lg cursor-pointer"
                        ]
                        ((if xboxConnected then
                            [ XboxHints.badgeSmall BtnA ]

                          else
                            []
                         )
                            ++ viewDefaultOfferLabel modal.defaultOffer
                        )
                    ]
                ]


viewTradeTile : Bool -> Bool -> Language -> HudActions msg -> TradeModalView -> Trading.Quote -> Html msg
viewTradeTile xboxConnected isCursor language actions modal quote =
    let
        owned =
            Trading.countOf quote.good modal.trading

        canSell =
            owned > 0

        canBuy =
            Trading.totalCargo modal.trading < Trading.capacity && modal.coins >= quote.buyPrice

        gId =
            Trading.goodId quote.good

        gName =
            T.goodName language quote.good

        focusStyles =
            if xboxConnected && isCursor then
                [ Attr.style "outline" ("3px solid " ++ Brand.legoYellow)
                , Attr.style "outline-offset" "1px"
                , Attr.style "box-shadow" "0 0 12px rgba(250, 200, 10, 0.45)"
                ]

            else
                []
    in
    div
        ([ Attr.class
            ("flex flex-col gap-2 p-2 rounded-2xl border "
                ++ (if quote.isExport then
                        "bg-amber-500/10 border-amber-400/30"

                    else
                        "bg-white/5 border-white/10"
                   )
            )
         , Attr.attribute "data-testid" ("trade-row-" ++ gId)
         ]
            ++ focusStyles
        )
        [ div [ Attr.class "flex items-center justify-between gap-2" ]
            [ div
                [ Attr.class ("w-9 h-9 rounded-xl flex items-center justify-center shrink-0 " ++ goodColorClass quote.good)
                , Attr.title gName
                , Attr.attribute "aria-label" gName
                ]
                [ goodIcon quote.good |> FeatherIcons.withSize 22 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ] ]
            , span [ Attr.class "text-sm font-black text-slate-200 tabular-nums" ] [ text ("×" ++ String.fromInt owned) ]
            ]
        , div [ Attr.class "grid grid-cols-2 gap-1.5" ]
            [ button
                [ Attr.type_ "button"
                , Attr.disabled (not canSell)
                , Events.onClick (actions.onSellGood quote.good)
                , Attr.attribute "data-testid" ("trade-sell-" ++ gId)
                , Attr.title (T.tradeSellLabel language ++ " " ++ gName)
                , Attr.attribute "aria-label" (T.tradeSellLabel language ++ " " ++ gName)
                , Attr.class
                    ("h-9 rounded-xl font-bold text-xs flex items-center justify-center gap-0.5 border "
                        ++ (if canSell then
                                "bg-sky-600/80 border-sky-400/50 text-white active:bg-sky-500 cursor-pointer"

                            else
                                "bg-slate-800/50 border-white/5 text-slate-500 cursor-not-allowed"
                           )
                    )
                ]
                [ XboxHints.smallHintOrIcon (xboxConnected && isCursor) BtnY (FeatherIcons.arrowUp |> FeatherIcons.withSize 12 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ])
                , text ("+" ++ String.fromInt quote.sellPrice)
                , coinBadgeIcon
                ]
            , button
                [ Attr.type_ "button"
                , Attr.disabled (not canBuy)
                , Events.onClick (actions.onBuyGood quote.good)
                , Attr.attribute "data-testid" ("trade-buy-" ++ gId)
                , Attr.title (T.tradeBuyLabel language ++ " " ++ gName)
                , Attr.attribute "aria-label" (T.tradeBuyLabel language ++ " " ++ gName)
                , Attr.class
                    ("h-9 rounded-xl font-bold text-xs flex items-center justify-center gap-0.5 border "
                        ++ (if canBuy then
                                "bg-amber-500 border-amber-300 text-slate-950 active:bg-amber-400 cursor-pointer"

                            else
                                "bg-slate-800/50 border-white/5 text-slate-500 cursor-not-allowed"
                           )
                    )
                ]
                [ XboxHints.smallHintOrIcon (xboxConnected && isCursor) BtnX (FeatherIcons.arrowDown |> FeatherIcons.withSize 12 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ])
                , text ("-" ++ String.fromInt quote.buyPrice)
                , coinBadgeIcon
                ]
            ]
        ]


viewDefaultOfferLabel : Trading.Offer -> List (Html msg)
viewDefaultOfferLabel offer =
    case offer of
        Buy good price ->
            [ text (String.fromInt price)
            , coinBadgeIcon
            , FeatherIcons.arrowRight |> FeatherIcons.withSize 16 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]
            , goodIcon good |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]
            , FeatherIcons.check |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]
            ]

        Sell good price ->
            [ goodIcon good |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]
            , FeatherIcons.arrowRight |> FeatherIcons.withSize 16 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]
            , text ("+" ++ String.fromInt price)
            , coinBadgeIcon
            , FeatherIcons.check |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]
            ]

        Close ->
            [ FeatherIcons.check |> FeatherIcons.withSize 24 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]
            ]
