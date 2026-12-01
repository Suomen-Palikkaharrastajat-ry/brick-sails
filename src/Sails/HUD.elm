module Sails.HUD exposing
    ( GoalKind(..)
    , HudActions
    , HudConfig
    , HudGoal
    , RoomShare
    , Side(..)
    , goalBearing
    , goalFullSizeFrom
    , goalHideWithin
    , goalOrbitOffset
    , goalScale
    , goalScreenAngle
    , healthColours
    , helpDialogId
    , hintReturnSeconds
    , hintVisible
    , roomQrButtonId
    , roomQrDialogId
    , showSteerButtons
    , shownGoals
    , viewHud
    , viewMinimalHealth
    , viewSailBadge
    , viewWrecked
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

import FeatherIcons
import Html exposing (Html, button, div, span, text)
import Html.Attributes as Attr
import Html.Events as Events
import I18n exposing (Language)
import Json.Decode as Decode
import QRCode
import Sails.Hull as Hull exposing (Hull)
import Sails.I18n as T
import Sails.Physics as Physics
import Sails.QrShare as QrShare
import Sails.Types exposing (Course, CourseProgress, SailingState, Wind)
import Svg
import Svg.Attributes as SA


type Side
    = Left
    | Right


{-| The kind of game objective an arrow badge points towards.
-}
type GoalKind
    = HarbourGoal
    | StandardGoal
    | PirateGoal
    | TreasureGoal


{-| A navigation goal indicating direction and distance to an objective.
-}
type alias HudGoal =
    { kind : GoalKind
    , angleDeg : Float
    , distanceM : Float
    }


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
    }


{-| Everything the race HUD shows (`viewHud`): the run, the boat, the
wind and weather, the controls' state, the goal hints round the boat and
whether they show (`hintVisible`, see the function of that name), whether
the land party may go ashore (`canLand`) or is ashore (`ashore`), and the
messages its buttons send.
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
    , countdown : Maybe Int
    , toast : Maybe String
    , sailLevel : Int
    , wind : Wind
    , weather : Maybe String
    , flash : Float
    , hull : Hull
    , hazards : { rocks : Bool, pounding : Bool }
    , nextHarbourDistance : Maybe Float
    , language : Language
    , canAnchor : Bool
    , isAnchored : Bool
    , canLand : Bool
    , ashore : Bool
    , showHelp : Bool
    , goals : List HudGoal
    , hintVisible : Bool
    , room : Maybe (RoomShare msg)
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


viewHud :
    HudConfig msg
    -> Html msg
viewHud cfg =
    div
        [ Attr.class "absolute inset-0 z-20 pointer-events-none select-none overflow-hidden text-white"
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
                , viewTopRightButtons cfg
                ]
            , viewToast cfg.toast
            , viewCountdown cfg.language cfg.countdown
            , div
                [ Attr.class "absolute bottom-0 left-0 flex flex-col items-start gap-2 pointer-events-auto pointer-coarse:bottom-24"
                , Attr.attribute "data-testid" "hud-steer-controls"
                ]
                [ if showSteerButtons cfg.tilt && (cfg.ashore || not cfg.isAnchored) then
                    div [ Attr.class "flex gap-3" ]
                        [ steerButton cfg.language cfg.actions Left
                        , steerButton cfg.language cfg.actions Right
                        ]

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
                            ( [ returnToShipButton cfg ], [ walkButton cfg ] )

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

                    exit =
                        if cfg.isAnchored then
                            [ exitButton cfg ]

                        else
                            []
                 in
                 anchorSlot ++ exit ++ rest
                )
            , viewHudGoals cfg.hintVisible cfg.goals
            , viewHudGoalsSummary cfg.language cfg.goals
            , viewHelpModal cfg.language cfg.showHelp cfg.actions.onToggleHelp
            , case cfg.room of
                Just room ->
                    viewRoomQrModal cfg.language room

                Nothing ->
                    text ""
            ]
        ]


{-| Seconds of sailing without a shot before the goal hints come back.
-}
hintReturnSeconds : Float
hintReturnSeconds =
    3


{-| Whether the goal hints round the boat show: not while the player is
shooting (`sinceShot`, the seconds since the last shot, under
`hintReturnSeconds`), again once at anchor or after that long without a
shot.
-}
hintVisible : { sinceShot : Float, anchored : Bool } -> Bool
hintVisible { sinceShot, anchored } =
    anchored || sinceShot >= hintReturnSeconds


{-| Floating navigation goal badges orbiting near the player's ship.
Each badge indicates an objective with an outward-pointing arrow, an icon describing its meaning,
and the distance in meters. While the player shoots they fade out (`visible`
False, see `hintVisible`) over 0.4 s and fade back in after; they stay in
place while hidden, so nothing moves when they come back.
-}
viewHudGoals : Bool -> List HudGoal -> Html msg
viewHudGoals visible allGoals =
    let
        goals =
            shownGoals allGoals
    in
    if List.isEmpty goals then
        text ""

    else
        div
            [ Attr.class "absolute inset-0 pointer-events-none overflow-hidden select-none"
            , Attr.attribute "data-testid" "hud-goals"
            , Attr.attribute "data-visible"
                (if visible then
                    "true"

                 else
                    "false"
                )
            , Attr.attribute "aria-hidden" "true"
            , Attr.style "opacity"
                (if visible then
                    "1"

                 else
                    "0"
                )
            , Attr.style "transition" "opacity 0.4s ease"
            ]
            (List.indexedMap viewHudGoal goals)


{-| Screen-reader summary of the active HUD goals, kept as a sibling outside the
moving `hud-goals` container so assistive technology does not chase frame-by-frame
badge transforms.
-}
viewHudGoalsSummary : Language -> List HudGoal -> Html msg
viewHudGoalsSummary language allGoals =
    let
        goals =
            shownGoals allGoals

        describe goal =
            let
                kindKey =
                    case goal.kind of
                        HarbourGoal ->
                            "harbour"

                        StandardGoal ->
                            "standard"

                        PirateGoal ->
                            "pirate"

                        TreasureGoal ->
                            "treasure"
            in
            T.goalKindLabel language kindKey ++ " " ++ String.fromInt (round goal.distanceM) ++ "m"

        summaryText =
            if List.isEmpty goals then
                ""

            else
                T.goalsSummaryPrefix language ++ ": " ++ String.join ", " (List.map describe goals)
    in
    div
        [ Attr.class "sr-only"
        , Attr.attribute "data-testid" "hud-goals-summary"
        ]
        [ text summaryText ]


{-| Compass bearing in degrees (0 along +z, 90 along +x, as the boat's
heading) from the ship at `from` to a goal at `to`, on the water. Nothing
when the goal is right on the ship (no direction to point).
-}
goalBearing : { a | x : Float, z : Float } -> { b | x : Float, z : Float } -> Maybe Float
goalBearing from to =
    let
        dx =
            to.x - from.x

        dz =
            to.z - from.z
    in
    if dx * dx + dz * dz < 1.0e-6 then
        Nothing

    else
        Just (atan2 dx dz * 180 / pi)


{-| The screen angle (degrees clockwise from straight up, in [-180, 180))
of a goal at compass bearing `goal` seen by a camera looking along compass
bearing `camera`. The compass grows to the left on screen (steering right
lowers the heading, see `Sails.Physics.step`), so this is camera minus goal,
the same turn as the wind arrow (`cameraYaw - wind.direction`). It wraps
across -180/180, so a goal behind the camera points down.
-}
goalScreenAngle : Float -> Float -> Float
goalScreenAngle camera goal =
    Physics.angleDiff camera goal


{-| Metres within which a goal's badge hides: the boat is on it (the
on-water arrows of `Sails.Render` hide within the same range).
-}
goalHideWithin : Float
goalHideWithin =
    8


{-| Metres from which a goal's badge shows at full size; nearer it shrinks.
-}
goalFullSizeFrom : Float
goalFullSizeFrom =
    40


{-| The badge's scale at a goal's distance: Nothing (hidden) within
`goalHideWithin`, shrinking to 0.7 as the boat closes in from
`goalFullSizeFrom`, 1 beyond.
-}
goalScale : Float -> Maybe Float
goalScale distanceM =
    if distanceM < goalHideWithin then
        Nothing

    else
        Just (clamp 0.7 1 (0.7 + 0.3 * (distanceM - goalHideWithin) / (goalFullSizeFrom - goalHideWithin)))


{-| The goals that get a badge, closest first (it takes the innermost orbit
and `data-nearest`): goals within `goalHideWithin` are left out; equal
distances keep their given order (harbour, standard, pirate).
-}
shownGoals : List HudGoal -> List HudGoal
shownGoals goals =
    goals
        |> List.filter (\g -> goalScale g.distanceM /= Nothing)
        |> List.sortBy .distanceM


{-| Pixel offset of the `index`th badge from the boat (50% 56% of the
screen) for a screen angle: on an orbit round the boat, staggered outward
by index so two goals on a similar bearing do not overlap.
-}
goalOrbitOffset : Int -> Float -> { x : Float, y : Float }
goalOrbitOffset index angleDeg =
    let
        radius =
            85.0 + toFloat index * 20.0
    in
    { x = radius * sin (degrees angleDeg)
    , y = -radius * cos (degrees angleDeg)
    }


viewHudGoal : Int -> HudGoal -> Html msg
viewHudGoal index goal =
    let
        offset =
            goalOrbitOffset index goal.angleDeg

        scale =
            Maybe.withDefault 1 (goalScale goal.distanceM)

        -- Clamped so a badge never leaves a narrow (phone) screen: its
        -- centre stays 56 px inside the sides and 24 px inside top and bottom.
        offsetX =
            "clamp(calc(56px - 50vw), " ++ String.fromFloat offset.x ++ "px, calc(50vw - 56px))"

        offsetY =
            "clamp(calc(24px - 56vh), " ++ String.fromFloat offset.y ++ "px, calc(44vh - 24px))"

        kindName =
            case goal.kind of
                HarbourGoal ->
                    "harbour"

                StandardGoal ->
                    "standard"

                PirateGoal ->
                    "pirate"

                TreasureGoal ->
                    "treasure"

        ( colorClasses, icon ) =
            case goal.kind of
                HarbourGoal ->
                    ( "bg-emerald-950/85 border-emerald-400/80 text-emerald-300 shadow-emerald-950/60"
                    , FeatherIcons.anchor
                    )

                StandardGoal ->
                    ( "bg-amber-950/85 border-amber-400/80 text-amber-300 shadow-amber-950/60"
                    , FeatherIcons.flag
                    )

                PirateGoal ->
                    ( "bg-rose-950/85 border-rose-400/80 text-rose-300 shadow-rose-950/60"
                    , FeatherIcons.crosshair
                    )

                -- The land treasure's X, in the treasure gold of the
                -- standard's badge.
                TreasureGoal ->
                    ( "bg-amber-950/85 border-amber-400/80 text-amber-300 shadow-amber-950/60"
                    , FeatherIcons.x
                    )
    in
    div
        [ Attr.class "absolute flex items-center gap-1.5 px-2 py-0.5 rounded-full border shadow-lg text-xs font-bold pointer-events-none select-none"
        , Attr.class colorClasses

        -- The hint moves every frame: by `transform` only (not `left` and
        -- `top`), so the browser does not lay the HUD out again; it lands in
        -- the same place. No CSS transition and no backdrop blur: the
        -- transform is set anew each frame, and a transition would start
        -- another transform animation on top of the running one every frame
        -- (stacking transforms in iOS Safari), and a blur under a layer that
        -- moves over the 3D canvas is redrawn each frame on its own GPU layer.
        , Attr.style "left" "50%"
        , Attr.style "top" "56%"
        , Attr.style "transform" ("translate(calc(-50% + " ++ offsetX ++ "), calc(-50% + " ++ offsetY ++ ")) scale(" ++ String.fromFloat scale ++ ")")
        , Attr.attribute "data-testid" "hud-goal"
        , Attr.attribute "data-goal-kind" kindName
        , Attr.attribute "data-nearest"
            (if index == 0 then
                "true"

             else
                "false"
            )
        ]
        [ span
            [ Attr.class "inline-flex items-center justify-center shrink-0"
            , Attr.style "transform" ("rotate(" ++ String.fromFloat goal.angleDeg ++ "deg)")
            ]
            [ FeatherIcons.arrowUp |> FeatherIcons.withSize 14 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ] ]
        , span
            [ Attr.class "inline-flex items-center justify-center shrink-0" ]
            [ icon |> FeatherIcons.withSize 13 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ] ]
        , span
            [ Attr.class "font-mono font-black text-[11px] tabular-nums leading-none" ]
            [ text (String.fromInt (round goal.distanceM) ++ "m") ]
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
            { icon = "text-red-400 animate-pulse", bar = "bg-red-500" }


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
                    [ Attr.class ("h-full transition-all duration-300 " ++ colours.bar)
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


{-| Top right: in a room game the room QR button, then the music toggle, then
the mute toggle (effects).
The controls help has no button here; the ? and H keys open it
(`viewHelpModal`).

The buttons toggle on `click` only. A `pointerdown` handler as well would
send the toggle twice on one tap (pointerdown, then the click that follows
it): the mute flipped back at once. `touch-action: manipulation` (in
`iconButton`) keeps the click quick on phones.

-}
viewTopRightButtons :
    { a
        | audioMuted : Bool
        , musicMuted : Bool
        , language : Language
        , room : Maybe (RoomShare msg)
        , actions : HudActions msg
    }
    -> Html msg
viewTopRightButtons { audioMuted, musicMuted, language, room, actions } =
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
            [ Attr.class "font-mono font-black inline-flex items-center"
            , Attr.style "height" "1.1rem"
            , Attr.style "line-height" "1.1rem"
            , Attr.style "color" "#f5c542"
            , Attr.style "font-size" "1.05rem"

            -- The digits sit about 0.145em above the box's centre in the
            -- fallback monospace font (measured with Liberation Mono in headless
            -- Chromium). Other monospace fonts will differ slightly.
            , Attr.style "transform" "translateY(0.145em)"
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


steerButton : Language -> HudActions msg -> Side -> Html msg
steerButton language actions side =
    let
        ( label, icon ) =
            case side of
                Left ->
                    ( T.steerLabel language True, FeatherIcons.chevronLeft )

                Right ->
                    ( T.steerLabel language False, FeatherIcons.chevronRight )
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
        [ icon |> FeatherIcons.withSize 40 |> FeatherIcons.toHtml [] ]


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
        , actions : HudActions msg
    }
    -> Html msg
anchorButton { canAnchor, isAnchored, language, actions } =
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
            ("w-16 h-16 flex items-center justify-center rounded-2xl border-2 font-black shadow-xl transition-all active:scale-95 pointer-events-auto cursor-pointer "
                ++ (if isAnchored then
                        "bg-amber-500 text-white border-amber-300 shadow-amber-500/40 ring-4 ring-amber-400/50"

                    else if canAnchor then
                        "bg-brand-yellow text-brand border-brand-yellow ring-4 ring-brand-yellow/60 animate-pulse scale-105"

                    else
                        "bg-slate-900/80 border-white/20 text-white active:bg-slate-800"
                   )
            )
        ]
        [ FeatherIcons.anchor
            |> FeatherIcons.withSize 32
            |> FeatherIcons.toHtml []
        ]


{-| The exit button ("back to boats"): the anchor's size, beside the anchor,
on the side towards the centre. Left of the anchor on a computer (`order-first`),
right of it on a phone (`pointer-coarse:order-none`, its place in the row).
-}
exitButton : { a | language : Language, actions : HudActions msg } -> Html msg
exitButton { language, actions } =
    button
        [ Attr.type_ "button"
        , Events.onClick actions.onExit
        , Attr.title (T.backToBoats language)
        , Attr.attribute "aria-label" (T.backToBoats language)
        , Attr.attribute "data-testid" "exit-button"
        , Attr.style "touch-action" "manipulation"
        , Attr.style "-webkit-user-select" "none"
        , Attr.style "user-select" "none"
        , Attr.class "order-first pointer-coarse:order-none w-16 h-16 flex items-center justify-center rounded-2xl border-2 shadow-xl transition-all active:scale-95 pointer-events-auto cursor-pointer bg-slate-900/80 border-white/20 text-white active:bg-slate-800"
        ]
        [ FeatherIcons.logOut |> FeatherIcons.withSize 32 |> FeatherIcons.toHtml [] ]


{-| The "Land party" button, stacked above the anchor button while the
party may go ashore (`canLand`): it sends the party to the nearest island.
Icon only (a flag), as wide as the anchor button under it; "Land party" is
its aria-label, and its title says what going ashore is for.
-}
landPartyButton : { a | language : Language, actions : HudActions msg } -> Html msg
landPartyButton { language, actions } =
    button
        [ Attr.type_ "button"
        , Events.onClick actions.onLandParty
        , Attr.title (T.landPartyHint language)
        , Attr.attribute "aria-label" (T.landPartyButton language)
        , Attr.attribute "data-testid" "land-party-button"
        , Attr.style "touch-action" "manipulation"
        , Attr.style "-webkit-user-select" "none"
        , Attr.style "user-select" "none"
        , Attr.class "w-16 h-16 flex items-center justify-center rounded-2xl border-2 shadow-xl transition-all active:scale-95 pointer-events-auto cursor-pointer bg-sky-600/90 border-sky-300 text-white"
        ]
        [ FeatherIcons.flag |> FeatherIcons.withSize 32 |> FeatherIcons.toHtml [] ]


{-| The "Return to ship" button, in the anchor button's place while the land
party is ashore (the anchor cannot be weighed meanwhile). Icon only, in the
anchor button's size; "Return to ship" is its title and aria-label.
-}
returnToShipButton : { a | language : Language, actions : HudActions msg } -> Html msg
returnToShipButton { language, actions } =
    button
        [ Attr.type_ "button"
        , Events.onClick actions.onReturnToShip
        , Attr.title (T.returnToShipButton language)
        , Attr.attribute "aria-label" (T.returnToShipButton language)
        , Attr.attribute "data-testid" "return-ship-button"
        , Attr.style "touch-action" "manipulation"
        , Attr.style "-webkit-user-select" "none"
        , Attr.style "user-select" "none"
        , Attr.class "w-16 h-16 flex items-center justify-center rounded-2xl border-2 shadow-xl transition-all active:scale-95 pointer-events-auto cursor-pointer bg-amber-500 text-white border-amber-300"
        ]
        [ FeatherIcons.cornerDownLeft |> FeatherIcons.withSize 32 |> FeatherIcons.toHtml [] ]


{-| The fire button's place while the land party is ashore: the "Walk"
button, held to walk the party forward (`onWalk True` on press, `onWalk
False` on release, as the steering buttons). Phones only (`pointer-coarse`),
as the fire button: a keyboard walks with W / S or Up / Down. Icon only, in
the fire button's size; "Walk" is its title and aria-label.
-}
walkButton : { a | language : Language, actions : HudActions msg } -> Html msg
walkButton { language, actions } =
    button
        ([ Attr.type_ "button"
         , Attr.title (T.walkButton language)
         , Attr.attribute "aria-label" (T.walkButton language)
         , Attr.attribute "data-testid" "walk-button"
         , Attr.attribute "data-no-click-sfx" ""
         , Attr.style "touch-action" "none"
         , Attr.style "-webkit-user-select" "none"
         , Attr.style "user-select" "none"
         , Attr.class "hidden pointer-coarse:flex w-20 h-20 items-center justify-center rounded-2xl border-2 shadow-xl pointer-events-auto cursor-pointer bg-sky-600/90 border-sky-300 text-white active:bg-sky-500"
         ]
            ++ holdEvents (actions.onWalk True) (actions.onWalk False)
        )
        [ FeatherIcons.navigation |> FeatherIcons.withSize 32 |> FeatherIcons.toHtml [] ]


{-| Fire button for phones, bottom right (`pointer-coarse`; hidden elsewhere,
where the F key and a click or tap on the sea fire). It sends the same
`onFire` as the F key and takes a pointer down, so it fires as the finger
lands; it dims while the guns reload, as the shoot hint did.
-}
fireButton :
    { a
        | cannonReady : Bool
        , language : Language
        , actions : HudActions msg
    }
    -> Html msg
fireButton { cannonReady, language, actions } =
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
            ("hidden pointer-coarse:flex w-20 h-20 items-center justify-center rounded-2xl border-2 shadow-xl transition-all active:scale-95 pointer-events-auto cursor-pointer "
                ++ (if cannonReady then
                        "bg-brand-red/90 border-brand-red/60 text-white ring-4 ring-brand-red/40"

                    else
                        "bg-slate-800/80 border-slate-600 text-slate-400"
                   )
            )
        ]
        [ (if cannonReady then
            FeatherIcons.crosshair

           else
            FeatherIcons.clock
          )
            |> FeatherIcons.withSize 32
            |> FeatherIcons.toHtml []
        ]


{-| Graphic icon keybinding help modal toggled by ? or H or the top-right button.

The backdrop (`help-backdrop`) is the panel's sibling, not its parent: a tap
on the backdrop closes the help, a tap inside the panel (`help-panel`) does
not, as only the panel's own close button does.

-}
viewHelpModal : Language -> Bool -> msg -> Html msg
viewHelpModal language isOpen onClose =
    if isOpen then
        div
            [ Attr.class "absolute inset-0 z-50 flex items-center justify-center pointer-events-auto p-4"
            ]
            [ div
                [ Attr.class "absolute inset-0 bg-black/60 backdrop-blur-sm"
                , Attr.attribute "data-testid" "help-backdrop"
                , Attr.attribute "aria-hidden" "true"
                , Events.onClick onClose
                ]
                []
            , div
                [ Attr.class "relative max-w-sm w-full max-h-full overflow-y-auto bg-slate-900/95 border border-white/15 rounded-3xl p-6 shadow-2xl text-white flex flex-col gap-5 focus:outline-none"
                , Attr.attribute "data-testid" "help-panel"
                , Attr.id helpDialogId
                , Attr.attribute "role" "dialog"
                , Attr.attribute "aria-modal" "true"
                , Attr.attribute "aria-labelledby" "hud-help-title"
                , Attr.tabindex -1
                , Attr.style "box-shadow" "0 25px 50px -12px rgba(0, 0, 0, 0.7)"
                ]
                [ div [ Attr.class "flex items-center justify-between border-b border-white/10 pb-3" ]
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
                        [ FeatherIcons.x |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ] ]
                    ]
                , div [ Attr.class "grid grid-cols-2 gap-3 text-sm font-semibold" ]
                    [ div [ Attr.class "flex items-center justify-between p-3 rounded-2xl bg-white/5 border border-white/10" ]
                        [ span [ Attr.class "px-2 py-1 rounded-lg bg-white/15 font-mono text-xs font-bold" ] [ text "A / D" ]
                        , FeatherIcons.navigation |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml (SA.class "text-sky-300" :: iconLabel (T.steerLabel language True ++ " / " ++ T.steerLabel language False))
                        ]
                    , div [ Attr.class "flex items-center justify-between p-3 rounded-2xl bg-white/5 border border-white/10" ]
                        [ span [ Attr.class "px-2 py-1 rounded-lg bg-white/15 font-mono text-xs font-bold" ] [ text "Q / E" ]
                        , FeatherIcons.wind |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml (SA.class "text-sky-300" :: iconLabel (T.sailStatusLabel language))
                        ]
                    , div [ Attr.class "flex items-center justify-between p-3 rounded-2xl bg-white/5 border border-white/10" ]
                        [ span [ Attr.class "px-2 py-1 rounded-lg bg-white/15 font-mono text-xs font-bold" ] [ text "Space" ]
                        , FeatherIcons.anchor |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml (SA.class "text-amber-300" :: iconLabel (T.dropAnchor language ++ " / " ++ T.weighAnchor language))
                        ]
                    , div [ Attr.class "flex items-center justify-between p-3 rounded-2xl bg-white/5 border border-white/10" ]
                        [ span [ Attr.class "px-2 py-1 rounded-lg bg-white/15 font-mono text-xs font-bold" ] [ text (T.cannonKeyBadge language) ]
                        , FeatherIcons.crosshair |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml (SA.class "text-red-400" :: iconLabel (T.fireTitle language))
                        ]
                    ]
                , div
                    [ Attr.class "flex items-center gap-2 text-xs text-slate-300 bg-white/5 p-3 rounded-xl border border-white/10"
                    , Attr.attribute "data-testid" "help-walk-keys"
                    ]
                    [ FeatherIcons.flag |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [ SA.class "text-sky-300 shrink-0", Attr.attribute "aria-hidden" "true" ]
                    , span [] [ text (T.walkKeysHelp language) ]
                    ]
                , div
                    [ Attr.class "flex items-center gap-2 text-xs text-slate-300 bg-white/5 p-3 rounded-xl border border-white/10"
                    , Attr.attribute "data-testid" "help-land-party"
                    ]
                    [ FeatherIcons.cornerDownLeft |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [ SA.class "text-amber-300 shrink-0", Attr.attribute "aria-hidden" "true" ]
                    , span [] [ text (T.landPartyHelp language) ]
                    ]
                , div [ Attr.class "flex items-center justify-between text-xs text-slate-300 bg-white/5 p-3 rounded-xl border border-white/10" ]
                    [ div
                        [ Attr.class "flex items-center gap-2"
                        , Attr.attribute "role" "img"
                        , Attr.attribute "aria-label" (T.tiltToSteerLabel language)
                        , Attr.title (T.tiltToSteerLabel language)
                        ]
                        [ FeatherIcons.smartphone |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [ SA.class "text-sky-300", Attr.attribute "aria-hidden" "true" ]
                        , FeatherIcons.rotateCw |> FeatherIcons.withSize 16 |> FeatherIcons.toHtml [ SA.class "text-slate-400", Attr.attribute "aria-hidden" "true" ]
                        ]
                    , FeatherIcons.anchor |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml (SA.class "text-amber-300" :: iconLabel (T.tapAnchorToMoorLabel language))
                    ]
                ]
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
                [ Attr.class "absolute inset-0 bg-black/60 backdrop-blur-sm"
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
viewToast : Maybe String -> Html msg
viewToast toast =
    div
        [ Attr.class "absolute left-0 right-0 top-[38%] flex justify-center"
        , Attr.attribute "role" "status"
        , Attr.attribute "aria-live" "polite"
        ]
        [ case toast of
            Just msg ->
                span [ Attr.class "px-4 py-1.5 rounded-full bg-brand/80 text-brand-yellow font-black text-lg tracking-wide shadow-lg" ]
                    [ text msg ]

            Nothing ->
                text ""
        ]


viewCountdown : Language -> Maybe Int -> Html msg
viewCountdown language countdown =
    div
        [ Attr.class "absolute inset-x-0 top-[14%] landscape:top-[4%] flex justify-center pointer-events-none"
        , Attr.attribute "role" "status"
        , Attr.attribute "aria-live" "assertive"
        , Attr.attribute "aria-atomic" "true"
        ]
        [ case countdown of
            Just n ->
                span [ Attr.class "text-7xl font-black text-amber-300 drop-shadow-[0_4px_8px_rgba(0,0,0,0.6)] font-mono" ]
                    [ text
                        (if n > 0 then
                            String.fromInt n

                         else
                            T.goBanner language
                        )
                    ]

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
viewWrecked language actions =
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
                    , Attr.class "px-4 h-11 rounded-xl bg-brand-yellow text-brand font-black"
                    ]
                    [ text (T.sailAgain language) ]
                , button
                    [ Attr.type_ "button"
                    , Events.onClick actions.onExit
                    , Attr.class "px-4 h-11 rounded-xl bg-slate-800 border border-white/10 text-white font-bold"
                    ]
                    [ text (T.backToBoats language) ]
                ]
            ]
        ]
