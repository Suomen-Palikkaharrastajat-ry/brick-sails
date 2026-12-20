module Pages.Shipyard exposing
    ( PlayMode(..)
    , PlayerSlot(..)
    , ShipyardActions
    , ShipyardFocus(..)
    , isOnlineMode
    , sailButtonId
    , seedInputId
    , viewShipyard
    )

{-| Start screen: the shared app header (title and mute), a framed preview of
the boat bobbing on the water with its name and loading state, the two main
buttons (build or edit your own ship, set sail), a track randomization section
(three icons for biome, season and weather that each step through their values on click, then a gauge for how
hostile the sea is (`Sails.Difficulty`) that steps through its four settings,
with a nautical chart visualization and copyable map seed below), and crew mode
toggles (solo, hot-seat split screen, 2-player online room, or 8-player online
fleet) with a visual preview and room-join row.
-}

import Component.Navbar as Navbar
import DesignTokens.Colors as Brand
import FeatherIcons
import Game.MapParams as MapParams exposing (Biome, Pick(..), Season, Selection, WeatherKind)
import Game.Quality as Quality exposing (QualityMode(..), QualityTier(..))
import Game.XboxHints as XboxHints exposing (Button(..))
import Html exposing (Html, button, div, input, p, section, span, text)
import Html.Attributes as Attr
import Html.Events exposing (onBlur, onClick, onInput)
import I18n exposing (Language)
import Json.Decode as Decode
import Sails.Chart as Chart
import Sails.Difficulty as Difficulty exposing (Difficulty)
import Sails.I18n as T
import Sails.MenuIcons as MenuIcons
import Sails.Render as Render
import Sails.ShipMesh exposing (ShipMesh)
import Sails.Types exposing (Boat, Course)
import Svg exposing (Svg)
import Svg.Attributes as SA


type PlayMode
    = SoloPlay
    | HotSeatTwoPlayer
    | OnlineTwoPlayer
    | OnlineGridSession


{-| Whether the selected Crew `PlayMode` hosts an online multiplayer room.
-}
isOnlineMode : PlayMode -> Bool
isOnlineMode mode =
    case mode of
        OnlineTwoPlayer ->
            True

        OnlineGridSession ->
            True

        SoloPlay ->
            False

        HotSeatTwoPlayer ->
            False


type PlayerSlot
    = SlotPlayer1
    | SlotPlayer2


type ShipyardFocus
    = FocusBuild
    | FocusSail
    | FocusBiome
    | FocusSeason
    | FocusWeather
    | FocusDifficulty
    | FocusMode1P
    | FocusMode2P
    | FocusModeOnline2P
    | FocusModeOnline8P
    | FocusSlotP1
    | FocusSlotP2
    | FocusFourthFraming
    | FocusPvpShooting
    | FocusDynamicSplit
    | FocusUnsinkableHull
    | FocusFreeBuilding
    | FocusQualityMode
    | FocusMusic
    | FocusFullscreen
    | FocusMute
    | FocusHelp


type alias ShipyardActions msg =
    { onStartSailing : msg
    , onContinueSavedGame : msg
    , onDeleteSavedGame : msg
    , onJoinMultiplayer : String -> msg
    , onRoomCodeChanged : String -> msg
    , onScanRoomCode : msg
    , onToggleMute : msg
    , onStartBuild : String -> msg
    , onEditShip : msg
    , onPickBiome : Pick Biome -> msg
    , onPickSeason : Pick Season -> msg
    , onPickWeather : Pick WeatherKind -> msg
    , onPickDifficulty : Difficulty -> msg
    , onEditSeed : msg
    , onSeedInput : String -> msg
    , onCommitSeed : msg
    , onCopyMapLink : msg
    , onKeepFocus : msg
    , onToggleMotion : msg
    , onToggleHelp : msg
    , onSetPlayMode : PlayMode -> msg
    , onSelectPlayerSlot : PlayerSlot -> msg
    , onToggleFourthFraming : msg
    , onTogglePvpShooting : msg
    , onToggleDynamicSplit : msg
    , onToggleUnsinkableHull : msg
    , onToggleFreeBuilding : msg
    , onCycleQualityMode : msg
    , onToggleMusic : msg
    , onToggleFullscreen : msg
    }


{-| Id of the seed field, focused when it opens.
-}
seedInputId : String
seedInputId =
    "sails-seed-input"


{-| Id of the set-sail button, focused when the saved game is deleted (its
delete button goes away).
-}
sailButtonId : String
sailButtonId =
    "sails-sail-button"


{-| Loading state of the selected boat's bricks.
-}
type alias Loading =
    { loaded : Int, total : Int }


viewShipyard :
    { boat : Boat
    , mesh : Maybe ShipMesh
    , loading : Maybe Loading
    , loadError : Maybe String
    , course : Course
    , chart : Chart.Chart
    , time : Float
    , audioMuted : Bool
    , viewportWidth : Int
    , viewportHeight : Int
    , roomCode : String
    , language : Language
    , hulls : List { id : String, name : String }
    , canEditShip : Bool
    , selection : Selection
    , difficulty : Difficulty
    , seedText : String
    , seedEditing : Bool
    , hasSavedGame : Bool
    , motionPaused : Bool
    , helpOpen : Bool
    , playMode : PlayMode
    , activeSlot : PlayerSlot
    , playerOneName : String
    , playerTwoName : String
    , fourthFraming : Bool
    , pvpShooting : Bool
    , dynamicSplit : Bool
    , unsinkableHull : Bool
    , freeBuilding : Bool
    , qualityMode : QualityMode
    , effectiveQuality : QualityTier
    , musicMuted : Bool
    , isFullscreen : Bool
    , xboxConnected : Bool
    , xboxFocus : Maybe ShipyardFocus
    , actions : ShipyardActions msg
    }
    -> Html msg
viewShipyard cfg =
    div
        [ Attr.class "fixed inset-0 overflow-y-auto overflow-x-hidden text-white font-sans select-none"
        , Attr.style "touch-action" "pan-y pinch-zoom"
        , Attr.style "background" ("linear-gradient(170deg, " ++ Brand.legoBlack ++ " 0%, #08263a 50%, " ++ Brand.legoBlack ++ " 100%)")
        , Attr.attribute "data-testid" "shipyard-page"
        ]
        [ viewHeader cfg
        , div
            [ Attr.class "w-full flex flex-col items-center px-4 py-4"
            , Attr.style "padding-left" "max(16px, env(safe-area-inset-left))"
            , Attr.style "padding-right" "max(16px, env(safe-area-inset-right))"
            , Attr.style "padding-bottom" "max(16px, env(safe-area-inset-bottom))"
            ]
            [ div [ Attr.class "w-full max-w-5xl flex flex-col gap-5", Attr.attribute "data-testid" "main-content" ]
                [ viewPlayerSlotSelector cfg
                , viewHero cfg
                , viewActionButtons cfg
                , case cfg.loadError of
                    Just err ->
                        p [ Attr.attribute "role" "alert", Attr.class "-mt-2 text-[11px] text-rose-300 font-bold text-center" ] [ text (T.shipLoadError cfg.language err) ]

                    Nothing ->
                        text ""
                , div
                    [ Attr.attribute "data-testid" "options-row"
                    , Attr.class "w-full grid grid-cols-1 md:grid-cols-2 lg:grid-cols-3 gap-4 items-stretch"
                    ]
                    [ viewTrackSection cfg
                    , viewCrew cfg
                    , viewConfigSection cfg
                    ]
                ]
            ]
        , viewHelpModal cfg.language cfg.xboxConnected cfg.helpOpen cfg.actions.onToggleHelp
        ]


focusAttrs : Bool -> List (Html.Attribute msg)
focusAttrs focused =
    if focused then
        [ Attr.style "outline" ("3px solid " ++ Brand.legoYellow)
        , Attr.style "outline-offset" "2px"
        , Attr.style "box-shadow" "0 0 14px rgba(250, 200, 10, 0.55)"
        ]

    else
        []


isFocusedTarget : { a | xboxConnected : Bool, xboxFocus : Maybe ShipyardFocus } -> ShipyardFocus -> Bool
isFocusedTarget cfg target =
    cfg.xboxConnected && cfg.xboxFocus == Just target


{-| Dual-player ship switcher shown when 2-player hot-seat mode is active.
-}
viewPlayerSlotSelector :
    { a
        | playMode : PlayMode
        , activeSlot : PlayerSlot
        , playerOneName : String
        , playerTwoName : String
        , xboxConnected : Bool
        , xboxFocus : Maybe ShipyardFocus
        , actions : ShipyardActions msg
    }
    -> Html msg
viewPlayerSlotSelector cfg =
    let
        slotButton isSelected btn prefix title slot target =
            button
                ([ Attr.type_ "button"
                 , onClick (cfg.actions.onSelectPlayerSlot slot)
                 , Attr.class
                    ("flex-1 flex items-center justify-center gap-2 py-2.5 px-4 rounded-xl font-bold text-sm cursor-pointer transition-all border "
                        ++ (if isSelected then
                                "bg-brand-yellow text-brand border-brand-yellow"

                            else
                                "bg-white/10 text-white border-white/15"
                           )
                    )
                 ]
                    ++ focusAttrs (isFocusedTarget cfg target)
                )
                [ XboxHints.smallHintOrIcon cfg.xboxConnected btn (span [] [ text prefix ])
                , span [ Attr.class "truncate" ] [ text title ]
                ]
    in
    if cfg.playMode == HotSeatTwoPlayer then
        div [ Attr.attribute "data-testid" "player-slot-selector", Attr.class "flex gap-3 w-full" ]
            [ slotButton (cfg.activeSlot == SlotPlayer1) BtnLB "⛵ P1:" cfg.playerOneName SlotPlayer1 FocusSlotP1
            , slotButton (cfg.activeSlot == SlotPlayer2) BtnRB "⚓ P2:" cfg.playerTwoName SlotPlayer2 FocusSlotP2
            ]

    else
        text ""


{-| The shared app header (as Brick Racer's): the title, then the mute
button.
-}
viewHeader : { a | audioMuted : Bool, language : Language, xboxConnected : Bool, xboxFocus : Maybe ShipyardFocus, actions : ShipyardActions msg } -> Html msg
viewHeader cfg =
    let
        audioMuted =
            cfg.audioMuted

        language =
            cfg.language

        actions =
            cfg.actions
    in
    div
        [ Attr.class "bg-brand"
        , Attr.attribute "data-testid" "header-navbar"
        , Attr.style "padding-top" "env(safe-area-inset-top)"
        , Attr.style "padding-left" "env(safe-area-inset-left)"
        , Attr.style "padding-right" "env(safe-area-inset-right)"
        ]
        [ Navbar.viewAppHeader
            { brand =
                Navbar.viewBrand
                    { href = "#"
                    , iconSrc = "/favicon.svg"
                    , title = T.title language
                    , onClick = Nothing
                    }
            , navLabel = T.title language
            , links = []
            , trailing =
                [ div [ Attr.class "flex gap-1.5" ]
                    [ button
                        ([ Attr.type_ "button"
                         , onClick actions.onToggleMute
                         , Attr.title (T.muteLabel language audioMuted)
                         , Attr.attribute "aria-label" (T.muteLabel language audioMuted)
                         , Attr.class "w-11 h-11 flex items-center justify-center rounded-lg text-white cursor-pointer hover:bg-brand-yellow hover:text-brand"
                         ]
                            ++ focusAttrs (isFocusedTarget cfg FocusMute)
                        )
                        [ XboxHints.hintOrIcon cfg.xboxConnected
                            BtnView
                            ((if audioMuted then
                                FeatherIcons.volumeX

                              else
                                FeatherIcons.volume2
                             )
                                |> FeatherIcons.withSize 20
                                |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]
                            )
                        ]
                    , button
                        ([ Attr.type_ "button"
                         , onClick actions.onToggleHelp
                         , Attr.attribute "data-testid" "shipyard-help"
                         , Attr.title (T.helpLabel language)
                         , Attr.attribute "aria-label" (T.helpLabel language)
                         , Attr.class "w-11 h-11 flex items-center justify-center rounded-lg text-white cursor-pointer hover:bg-brand-yellow hover:text-brand"
                         ]
                            ++ focusAttrs (isFocusedTarget cfg FocusHelp)
                        )
                        [ XboxHints.hintOrIcon cfg.xboxConnected
                            BtnStart
                            (FeatherIcons.helpCircle
                                |> FeatherIcons.withSize 20
                                |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]
                            )
                        ]
                    ]
                ]
            , menuToggle = Nothing
            , sticky = False
            }
        ]


{-| The framed preview of the selected boat on the water of the map's sea,
with its name and loading state at the top left and its speed and turning
bars at the bottom left.
-}
viewHero :
    { a
        | boat : Boat
        , mesh : Maybe ShipMesh
        , loading : Maybe Loading
        , course : Course
        , time : Float
        , viewportWidth : Int
        , viewportHeight : Int
        , language : Language
        , hasSavedGame : Bool
        , motionPaused : Bool
        , actions : ShipyardActions msg
    }
    -> Html msg
viewHero { boat, mesh, loading, course, time, viewportWidth, viewportHeight, language, hasSavedGame, motionPaused, actions } =
    let
        heroWidth =
            clamp 288 1024 (viewportWidth - 32)

        heroHeight =
            clamp 240 500 (round (toFloat viewportHeight * 0.46))

        motionLabel =
            if motionPaused then
                T.playPreviewLabel language

            else
                T.pausePreviewLabel language

        motionIcon =
            if motionPaused then
                FeatherIcons.play

            else
                FeatherIcons.pause
    in
    div
        [ Attr.class "relative w-full shrink-0 rounded-2xl overflow-hidden border border-white/10 bg-brand"
        , Attr.style "height" (String.fromInt heroHeight ++ "px")
        , Attr.attribute "data-testid" "hero-preview"
        ]
        [ Render.renderShipyard course.map mesh time heroWidth heroHeight
        , span
            [ Attr.class "sr-only"
            , Attr.attribute "role" "status"
            , Attr.attribute "aria-live" "polite"
            , Attr.attribute "aria-atomic" "true"
            ]
            [ text (loadingAnnouncement language mesh loading) ]
        , div [ Attr.class "absolute top-3 left-3 flex items-center gap-2 pointer-events-none" ]
            [ span [ Attr.class "px-3 py-1.5 rounded-xl bg-brand/90 border border-white/20 text-xs font-bold" ]
                [ text (T.boatName language boat.name) ]
            , if hasSavedGame then
                span [ Attr.class "px-3 py-1.5 rounded-xl bg-amber-400 text-brand text-xs font-bold", Attr.attribute "data-testid" "saved-game-badge" ]
                    [ text (T.savedGameBadge language) ]

              else
                text ""
            , case ( mesh, loading ) of
                ( Nothing, Just l ) ->
                    span [ Attr.class "px-3 py-1.5 rounded-xl bg-sky-600/90 text-xs font-semibold" ]
                        [ text (T.loadingBricks language l.loaded (max l.loaded l.total)) ]

                _ ->
                    text ""
            ]
        , if hasSavedGame then
            button
                [ Attr.type_ "button"
                , onClick actions.onDeleteSavedGame
                , Attr.title (T.deleteSavedGame language)
                , Attr.attribute "aria-label" (T.deleteSavedGame language)
                , Attr.attribute "data-testid" "delete-saved-game-button"
                , Attr.class "absolute top-3 right-3 w-11 h-11 flex items-center justify-center rounded-xl bg-slate-900/80 border border-white/20 text-white cursor-pointer pointer-events-auto active:bg-rose-700"
                ]
                [ FeatherIcons.trash2 |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ] ]

          else
            text ""
        , div [ Attr.class "absolute bottom-2 left-2 flex items-center gap-3 px-2.5 py-1.5 rounded-lg bg-brand/70 text-[11px] pointer-events-none" ]
            [ statBar FeatherIcons.fastForward (T.speedLabel language) ((boat.topSpeed - 7) / 3.2)
            , statBar FeatherIcons.rotateCw (T.turnLabel language) ((boat.turnRate - 50) / 80)
            ]
        , button
            [ Attr.type_ "button"
            , onClick actions.onToggleMotion
            , Attr.title motionLabel
            , Attr.attribute "aria-label" motionLabel
            , Attr.attribute "aria-pressed"
                (if motionPaused then
                    "true"

                 else
                    "false"
                )
            , Attr.attribute "data-testid" "shipyard-motion-toggle"
            , Attr.class "absolute bottom-2 right-2 w-11 h-11 flex items-center justify-center rounded-xl bg-slate-900/80 border border-white/20 text-white cursor-pointer pointer-events-auto active:bg-slate-800"
            ]
            [ motionIcon |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ] ]
        ]


loadingAnnouncement : Language -> Maybe ShipMesh -> Maybe Loading -> String
loadingAnnouncement language mesh loading =
    case ( mesh, loading ) of
        ( Just _, _ ) ->
            T.bricksReadyLabel language

        ( Nothing, Just l ) ->
            let
                total =
                    max 1 l.total

                pct =
                    clamp 0 100 ((l.loaded * 100) // total)

                milestone =
                    (pct // 25) * 25
            in
            T.loadingBricks language ((milestone * total) // 100) total

        ( Nothing, Nothing ) ->
            ""


{-| The two main buttons under the preview: open the ship editor (edit
"Your ship" when it stands on a starter hull, else build on the first hull),
and set sail.
-}
viewActionButtons :
    { a
        | language : Language
        , hulls : List { id : String, name : String }
        , canEditShip : Bool
        , hasSavedGame : Bool
        , playMode : PlayMode
        , activeSlot : PlayerSlot
        , xboxConnected : Bool
        , xboxFocus : Maybe ShipyardFocus
        , actions : ShipyardActions msg
    }
    -> Html msg
viewActionButtons cfg =
    let
        language =
            cfg.language

        actions =
            cfg.actions

        slotSuffix =
            if cfg.playMode == HotSeatTwoPlayer then
                case cfg.activeSlot of
                    SlotPlayer1 ->
                        " (P1)"

                    SlotPlayer2 ->
                        " (P2)"

            else
                ""

        builderButton =
            if cfg.canEditShip then
                Just ( actions.onEditShip, T.editShipButton language ++ slotSuffix )

            else
                List.head cfg.hulls |> Maybe.map (\hull -> ( actions.onStartBuild hull.id, T.buildOwnShip language ++ slotSuffix ))

        -- With a saved game waiting, the set-sail button continues it (except when hosting an online room).
        canResumeSaved =
            cfg.hasSavedGame && not (isOnlineMode cfg.playMode)

        sailMsg =
            if canResumeSaved then
                actions.onContinueSavedGame

            else
                actions.onStartSailing

        sailLabel =
            if canResumeSaved then
                T.continueSavedGame language

            else
                T.setSail language
    in
    div [ Attr.class "flex flex-col sm:flex-row gap-3 w-full", Attr.attribute "data-testid" "action-buttons" ]
        [ case builderButton of
            Just ( msg, label ) ->
                button
                    ([ Attr.type_ "button"
                     , onClick msg
                     , Attr.title label
                     , Attr.attribute "aria-label" label
                     , Attr.attribute "data-testid" "build-action-button"
                     , Attr.class "flex-1 min-h-[52px] flex items-center justify-center gap-2.5 py-3.5 px-6 rounded-xl bg-white/10 border border-white/25 text-white font-extrabold text-base cursor-pointer transition-colors active:bg-white/20"
                     ]
                        ++ focusAttrs (isFocusedTarget cfg FocusBuild)
                    )
                    [ XboxHints.hintOrIcon cfg.xboxConnected BtnX (FeatherIcons.tool |> FeatherIcons.withSize 22 |> FeatherIcons.toHtml [])
                    , span [] [ text label ]
                    ]

            Nothing ->
                text ""
        , button
            ([ Attr.type_ "button"
             , onClick sailMsg
             , Attr.title sailLabel
             , Attr.attribute "aria-label" sailLabel
             , Attr.attribute "data-tilt-start" ""
             , Attr.attribute "data-testid" "sail-action-button"
             , Attr.id sailButtonId
             , Attr.class "flex-1 min-h-[52px] flex items-center justify-center gap-2.5 py-3.5 px-6 rounded-xl bg-brand-yellow text-brand font-extrabold text-base uppercase tracking-widest cursor-pointer transition-colors shadow-lg shadow-brand-yellow/30 active:brightness-110"
             ]
                ++ focusAttrs (isFocusedTarget cfg FocusSail)
            )
            [ XboxHints.hintOrIcon cfg.xboxConnected BtnA (FeatherIcons.play |> FeatherIcons.withSize 22 |> FeatherIcons.toHtml [])
            , span [] [ text sailLabel ]
            ]
        ]


{-| Track selection: three icons representing the feature axes (biome,
season, weather) that cycle when clicked, and after them the sea setting's
gauge (`difficultyButton`).
Below the icon row is the right-aligned code + seed without explanation and a small
icon to copy it to clipboard. Clicking the code + seed enables inline editing.
-}
viewTrackSection :
    { a
        | language : Language
        , selection : Selection
        , difficulty : Difficulty
        , seedText : String
        , seedEditing : Bool
        , chart : Chart.Chart
        , xboxConnected : Bool
        , xboxFocus : Maybe ShipyardFocus
        , actions : ShipyardActions msg
    }
    -> Html msg
viewTrackSection cfg =
    let
        labels =
            T.mapPickerLabels cfg.language

        world =
            MapParams.resolve cfg.selection

        codeText =
            MapParams.toCode world

        labelText =
            case cfg.language of
                I18n.Fi ->
                    "Maailma"

                I18n.En ->
                    "World"
    in
    div
        [ Attr.class "flex flex-row items-stretch gap-3 p-3 rounded-2xl bg-[#0d2235]/95 border border-white/10 w-full h-full"
        , Attr.attribute "data-testid" "track-section"
        ]
        [ div
            [ Attr.class "flex items-center justify-center select-none shrink-0 pr-3 border-r border-white/10"
            , Attr.attribute "aria-hidden" "true"
            ]
            [ span
                [ Attr.class "text-xs font-black uppercase tracking-widest text-brand-yellow"
                , Attr.style "writing-mode" "vertical-rl"
                , Attr.style "transform" "rotate(180deg)"
                ]
                [ text labelText ]
            ]
        , div
            [ Attr.class "flex-1 flex flex-col justify-between gap-2 min-w-0" ]
            [ div [ Attr.class "flex flex-wrap items-center justify-center sm:justify-start gap-3", Attr.attribute "data-testid" "track-axes-row" ]
                [ worldButton cfg.language
                    { label = labels.biome
                    , valueName = labels.biomeName world.biome
                    , pick = cfg.selection.biome
                    , icon = MenuIcons.biome world.biome
                    , onPick = cfg.actions.onPickBiome (cycle MapParams.allBiomes cfg.selection.biome world.biome)
                    , focused = isFocusedTarget cfg FocusBiome
                    }
                , worldButton cfg.language
                    { label = labels.season
                    , valueName = labels.seasonName world.season
                    , pick = cfg.selection.season
                    , icon = MenuIcons.season world.season
                    , onPick = cfg.actions.onPickSeason (cycle MapParams.allSeasons cfg.selection.season world.season)
                    , focused = isFocusedTarget cfg FocusSeason
                    }
                , worldButton cfg.language
                    { label = labels.weather
                    , valueName = labels.weatherName world.weather
                    , pick = cfg.selection.weather
                    , icon = MenuIcons.weather world.weather
                    , onPick = cfg.actions.onPickWeather (cycle (MapParams.allowedWeathers world.biome world.season) cfg.selection.weather world.weather)
                    , focused = isFocusedTarget cfg FocusWeather
                    }
                , span [ Attr.class "w-px h-8 bg-white/15 mx-1", Attr.attribute "aria-hidden" "true" ] []
                , difficultyButton cfg.language (isFocusedTarget cfg FocusDifficulty) cfg.difficulty cfg.actions.onPickDifficulty
                ]
            , Chart.view (T.nauticalChartLabel cfg.language) cfg.chart
            , div [ Attr.class "flex items-center justify-end gap-1.5 pt-1", Attr.attribute "data-testid" "track-seed-row" ]
                [ if cfg.seedEditing then
                    input
                        [ Attr.type_ "text"
                        , Attr.id seedInputId
                        , Attr.value cfg.seedText
                        , onInput cfg.actions.onSeedInput
                        , onBlur cfg.actions.onCommitSeed
                        , Html.Events.on "keydown" (enterKey cfg.actions.onCommitSeed)
                        , Attr.attribute "aria-label" labels.seed
                        , Attr.attribute "autocomplete" "off"
                        , Attr.attribute "inputmode" "text"
                        , Attr.attribute "data-testid" "track-seed-input"
                        , Attr.class "min-w-[14rem] max-w-full min-h-[44px] px-2.5 rounded-md bg-slate-900/80 border border-slate-400/30 text-base sm:text-xs font-mono text-white text-right"
                        ]
                        []

                  else
                    button
                        [ Attr.type_ "button"
                        , onClick cfg.actions.onEditSeed
                        , Attr.title (T.editSeed cfg.language)
                        , Attr.attribute "aria-label" (T.editSeed cfg.language)
                        , Attr.attribute "data-testid" "track-seed-display"
                        , Attr.class "min-h-[44px] px-2 rounded-md text-xs font-mono text-slate-400 cursor-pointer hover:text-white transition-colors"
                        ]
                        [ text codeText ]
                , button
                    [ Attr.type_ "button"
                    , onClick cfg.actions.onCopyMapLink
                    , Html.Events.preventDefaultOn "mousedown" (Decode.succeed ( cfg.actions.onKeepFocus, True ))
                    , Attr.title (T.copyLink cfg.language)
                    , Attr.attribute "aria-label" (T.copyLink cfg.language)
                    , Attr.attribute "data-testid" "track-seed-copy"
                    , Attr.class "w-11 h-11 flex items-center justify-center rounded-md text-slate-400 cursor-pointer hover:text-white transition-colors"
                    ]
                    [ FeatherIcons.copy |> FeatherIcons.withSize 14 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ] ]
                ]
            ]
        ]


{-| A world setting's button: the icon of the value the map has, marked when
it is chosen rather than left to chance. A press steps to the next value.
-}
worldButton :
    Language
    ->
        { label : String
        , valueName : String
        , pick : Pick a
        , icon : FeatherIcons.Icon
        , onPick : msg
        , focused : Bool
        }
    -> Html msg
worldButton language { label, valueName, pick, icon, onPick, focused } =
    let
        ( description, look ) =
            case pick of
                Any ->
                    ( label ++ ": " ++ valueName ++ ", " ++ T.byChance language
                    , "bg-white/5 border-white/15 border-dashed text-white"
                    )

                Exactly _ ->
                    ( label ++ ": " ++ valueName
                    , "bg-brand-yellow/20 border-brand-yellow/60 text-brand-yellow"
                    )
    in
    button
        ([ Attr.type_ "button"
         , onClick onPick
         , Attr.title description
         , Attr.attribute "aria-label" description
         , Attr.class ("w-12 h-12 flex items-center justify-center rounded-xl border cursor-pointer transition-colors " ++ look)
         ]
            ++ focusAttrs focused
        )
        [ icon |> FeatherIcons.withSize 22 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ] ]


{-| The sea setting's button (`Sails.Difficulty`): a gauge whose needle
shows the setting, from an empty sea to the full hostile fleet. It is always
the player's choice, never left to chance, so it has the chosen look. A
press steps to the next setting, wrapping round to an empty sea.
-}
difficultyButton : Language -> Bool -> Difficulty -> (Difficulty -> msg) -> Html msg
difficultyButton language focused difficulty onPick =
    let
        description =
            T.difficultyLabel language ++ ": " ++ T.difficultyName language difficulty
    in
    button
        ([ Attr.type_ "button"
         , onClick (onPick (Difficulty.next difficulty))
         , Attr.title description
         , Attr.attribute "aria-label" description
         , Attr.attribute "data-testid" "track-difficulty-button"
         , Attr.class "w-12 h-12 flex items-center justify-center rounded-xl border cursor-pointer transition-colors bg-brand-yellow/20 border-brand-yellow/60 text-brand-yellow"
         ]
            ++ focusAttrs focused
        )
        [ MenuIcons.difficulty difficulty |> FeatherIcons.withSize 22 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ] ]


{-| The next pick of a world setting: steps from the currently shown value to
the next value in the list, wrapping around to the first.
-}
cycle : List a -> Pick a -> a -> Pick a
cycle values _ shown =
    case dropUntil shown values of
        _ :: next :: _ ->
            Exactly next

        _ ->
            List.head values |> Maybe.map Exactly |> Maybe.withDefault Any


dropUntil : a -> List a -> List a
dropUntil value values =
    case values of
        [] ->
            []

        first :: rest ->
            if first == value then
                values

            else
                dropUntil value rest


enterKey : msg -> Decode.Decoder msg
enterKey msg =
    Decode.field "key" Decode.string
        |> Decode.andThen
            (\key ->
                if key == "Enter" then
                    Decode.succeed msg

                else
                    Decode.fail "not Enter"
            )


{-| Crew play mode toggles (1P solo, 2P hot-seat, 2P online room, 8P online
fleet), a visual preview of the chosen setup, and a dedicated row to enter or
scan a room code to join.
-}
viewCrew :
    { a
        | language : Language
        , roomCode : String
        , playMode : PlayMode
        , xboxConnected : Bool
        , xboxFocus : Maybe ShipyardFocus
        , actions : ShipyardActions msg
    }
    -> Html msg
viewCrew cfg =
    let
        language =
            cfg.language

        roomCode =
            cfg.roomCode

        actions =
            cfg.actions

        labelText =
            case language of
                I18n.Fi ->
                    "Miehistö"

                I18n.En ->
                    "Crew"

        modeBtn testId mode icon label target =
            let
                isSelected =
                    cfg.playMode == mode
            in
            button
                ([ Attr.type_ "button"
                 , onClick (actions.onSetPlayMode mode)
                 , Attr.title label
                 , Attr.attribute "aria-label" label
                 , Attr.attribute "data-testid" testId
                 , Attr.attribute "aria-pressed"
                    (if isSelected then
                        "true"

                     else
                        "false"
                    )
                 , Attr.class
                    ("w-11 h-11 flex items-center justify-center rounded-xl border cursor-pointer transition-colors "
                        ++ (if isSelected then
                                "bg-brand-yellow text-brand border-brand-yellow"

                            else
                                "bg-slate-900/65 text-white border-white/15 hover:border-white/40"
                           )
                    )
                 ]
                    ++ focusAttrs (isFocusedTarget cfg target)
                )
                [ icon |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ] ]
    in
    section
        [ Attr.attribute "aria-label" (T.crewHeading language)
        , Attr.attribute "data-testid" "crew-section"
        , Attr.class "flex flex-row items-stretch gap-3 p-3 rounded-2xl bg-[#0d2235]/95 border border-white/10 w-full h-full"
        ]
        [ div
            [ Attr.class "flex items-center justify-center select-none shrink-0 pr-3 border-r border-white/10"
            , Attr.attribute "aria-hidden" "true"
            ]
            [ span
                [ Attr.class "text-xs font-black uppercase tracking-widest text-brand-yellow"
                , Attr.style "writing-mode" "vertical-rl"
                , Attr.style "transform" "rotate(180deg)"
                ]
                [ text labelText ]
            ]
        , div
            [ Attr.class "flex-1 flex flex-col justify-between gap-2 min-w-0" ]
            [ div [ Attr.class "flex flex-wrap items-center justify-center sm:justify-start gap-2", Attr.attribute "data-testid" "crew-controls-row" ]
                [ div [ Attr.attribute "data-testid" "hotseat-options", Attr.attribute "role" "group", Attr.class "flex flex-wrap items-center rounded-xl p-1 gap-1 bg-slate-900/85" ]
                    [ modeBtn "mode-solo" SoloPlay FeatherIcons.user (T.soloModeLabel language) FocusMode1P
                    , modeBtn "mode-hotseat" HotSeatTwoPlayer FeatherIcons.users (T.hotSeatModeLabel language) FocusMode2P
                    , span [ Attr.class "w-px h-7 bg-white/15 mx-1 self-center", Attr.attribute "aria-hidden" "true" ] []
                    , modeBtn "mode-online-2p" OnlineTwoPlayer FeatherIcons.globe (T.hostTitle language 2) FocusModeOnline2P
                    , modeBtn "mode-online-8p" OnlineGridSession FeatherIcons.tv (T.hostTitle language 8) FocusModeOnline8P
                    ]
                ]
            , viewCrewVisual language cfg.playMode roomCode
            , div [ Attr.class "flex items-center gap-2 w-full", Attr.attribute "data-testid" "crew-join-row" ]
                [ input
                    [ Attr.type_ "text"
                    , Attr.value roomCode
                    , onInput actions.onRoomCodeChanged
                    , Attr.placeholder (T.roomCodePlaceholder language)
                    , Attr.attribute "aria-label" (T.roomCodeLabel language)
                    , Attr.attribute "autocomplete" "off"
                    , Attr.attribute "data-testid" "crew-room-input"
                    , Attr.class "flex-1 min-w-0 min-h-[44px] px-3 rounded-lg bg-slate-900/80 border border-slate-400/30 text-base sm:text-xs font-mono text-white placeholder:text-slate-400"
                    ]
                    []
                , scanRoomButton language actions.onScanRoomCode
                , iconButton (actions.onJoinMultiplayer roomCode) (T.joinRace language) FeatherIcons.logIn
                ]
            , viewCrewStatusRow language cfg.playMode roomCode
            ]
        ]


{-| Graphic visualization of the active Crew mode (1P screen, dynamic hot-seat
split screen, 2P linked screens, or 2–8P online fleet grid).
-}
viewCrewVisual : Language -> PlayMode -> String -> Html msg
viewCrewVisual language playMode roomCode =
    let
        modeKey =
            case playMode of
                SoloPlay ->
                    "solo"

                HotSeatTwoPlayer ->
                    "hotseat"

                OnlineTwoPlayer ->
                    "online-2p"

                OnlineGridSession ->
                    "online-8p"

        graticule =
            [ 64, 128, 192, 256 ]
                |> List.map
                    (\gx ->
                        Svg.line
                            [ SA.x1 (String.fromInt gx)
                            , SA.y1 "6"
                            , SA.x2 (String.fromInt gx)
                            , SA.y2 "134"
                            , SA.stroke "rgba(255,255,255,0.05)"
                            , SA.strokeWidth "0.75"
                            ]
                            []
                    )
                |> (++)
                    ([ 35, 70, 105 ]
                        |> List.map
                            (\gy ->
                                Svg.line
                                    [ SA.x1 "6"
                                    , SA.y1 (String.fromInt gy)
                                    , SA.x2 "314"
                                    , SA.y2 (String.fromInt gy)
                                    , SA.stroke "rgba(255,255,255,0.05)"
                                    , SA.strokeWidth "0.75"
                                    ]
                                    []
                            )
                    )

        screenFrame x y w h accent =
            Svg.rect
                [ SA.x (String.fromFloat x)
                , SA.y (String.fromFloat y)
                , SA.width (String.fromFloat w)
                , SA.height (String.fromFloat h)
                , SA.rx "8"
                , SA.fill "#0b243b"
                , SA.stroke accent
                , SA.strokeWidth "1.5"
                ]
                []

        miniShip cx cy scale sailColor =
            let
                s =
                    String.fromFloat
            in
            Svg.g [ SA.transform ("translate(" ++ s cx ++ "," ++ s cy ++ ") scale(" ++ s scale ++ ")") ]
                [ Svg.path
                    [ SA.d "M -18 8 L -11 16 L 12 16 L 19 8 Z"
                    , SA.fill "#e2e8f0"
                    ]
                    []
                , Svg.line
                    [ SA.x1 "0"
                    , SA.y1 "-18"
                    , SA.x2 "0"
                    , SA.y2 "8"
                    , SA.stroke "#cbd5e1"
                    , SA.strokeWidth "2"
                    ]
                    []
                , Svg.path
                    [ SA.d "M 1 -16 L 16 4 L 1 4 Z"
                    , SA.fill sailColor
                    ]
                    []
                , Svg.path
                    [ SA.d "M -1 -12 L -11 3 L -1 3 Z"
                    , SA.fill sailColor
                    , SA.opacity "0.75"
                    ]
                    []
                ]

        badge cx cy label bgColor textColor =
            Svg.g []
                [ Svg.rect
                    [ SA.x (String.fromFloat (cx - 18))
                    , SA.y (String.fromFloat (cy - 9))
                    , SA.width "36"
                    , SA.height "18"
                    , SA.rx "9"
                    , SA.fill bgColor
                    ]
                    []
                , Svg.text_
                    [ SA.x (String.fromFloat cx)
                    , SA.y (String.fromFloat (cy + 3.5))
                    , SA.textAnchor "middle"
                    , SA.fill textColor
                    , SA.fontSize "10"
                    , SA.fontWeight "800"
                    ]
                    [ Svg.text label ]
                ]

        waveLine x1 y x2 =
            Svg.path
                [ SA.d
                    ("M "
                        ++ String.fromFloat x1
                        ++ " "
                        ++ String.fromFloat y
                        ++ " Q "
                        ++ String.fromFloat ((x1 + x2) * 0.5)
                        ++ " "
                        ++ String.fromFloat (y - 5)
                        ++ " "
                        ++ String.fromFloat x2
                        ++ " "
                        ++ String.fromFloat y
                    )
                , SA.fill "none"
                , SA.stroke "rgba(56, 189, 248, 0.35)"
                , SA.strokeWidth "1.5"
                ]
                []

        sceneNodes =
            case playMode of
                SoloPlay ->
                    [ screenFrame 54 16 212 108 "rgba(250, 200, 10, 0.7)"
                    , waveLine 74 96 246
                    , miniShip 160 66 1.25 Brand.legoYellow
                    , badge 244 32 "1P" Brand.legoYellow Brand.legoBlack
                    ]

                HotSeatTwoPlayer ->
                    [ screenFrame 24 16 272 108 "rgba(250, 200, 10, 0.7)"
                    , waveLine 36 96 148
                    , waveLine 172 96 284
                    , Svg.line
                        [ SA.x1 "160"
                        , SA.y1 "22"
                        , SA.x2 "160"
                        , SA.y2 "118"
                        , SA.stroke "rgba(255,255,255,0.45)"
                        , SA.strokeWidth "1.5"
                        , SA.strokeDasharray "4 4"
                        ]
                        []
                    , Svg.path
                        [ SA.d "M 148 30 L 141 34 L 148 38 M 172 30 L 179 34 L 172 38"
                        , SA.fill "none"
                        , SA.stroke "rgba(255,255,255,0.55)"
                        , SA.strokeWidth "1.5"
                        , SA.strokeLinecap "round"
                        , SA.strokeLinejoin "round"
                        ]
                        []
                    , miniShip 92 68 1.05 Brand.legoYellow
                    , miniShip 228 68 1.05 "#38bdf8"
                    , badge 52 32 "P1" Brand.legoYellow Brand.legoBlack
                    , badge 268 32 "P2" "#38bdf8" Brand.legoBlack
                    ]

                OnlineTwoPlayer ->
                    [ Svg.path
                        [ SA.d "M 122 46 Q 160 12 198 46"
                        , SA.fill "none"
                        , SA.stroke Brand.legoYellow
                        , SA.strokeWidth "1.75"
                        , SA.strokeDasharray "4 3"
                        ]
                        []
                    , Svg.circle [ SA.cx "160", SA.cy "29", SA.r "4", SA.fill Brand.legoYellow ] []
                    , screenFrame 20 26 112 94 "rgba(250, 200, 10, 0.7)"
                    , screenFrame 188 26 112 94 "rgba(56, 189, 248, 0.65)"
                    , waveLine 32 94 120
                    , waveLine 200 94 288
                    , miniShip 76 70 0.95 Brand.legoYellow
                    , miniShip 244 70 0.95 "#38bdf8"
                    , badge 160 98 "2P" Brand.legoYellow Brand.legoBlack
                    ]

                OnlineGridSession ->
                    let
                        tileCoords =
                            [ ( 24, 18, Brand.legoYellow )
                            , ( 92, 18, "#38bdf8" )
                            , ( 168, 18, "#38bdf8" )
                            , ( 236, 18, "#38bdf8" )
                            , ( 24, 78, "#38bdf8" )
                            , ( 92, 78, "#38bdf8" )
                            , ( 168, 78, "#38bdf8" )
                            , ( 236, 78, Brand.legoYellow )
                            ]

                        tile ( tx, ty, col ) =
                            Svg.g []
                                [ screenFrame tx ty 60 44 "rgba(255,255,255,0.22)"
                                , miniShip (tx + 30) (ty + 22) 0.58 col
                                ]
                    in
                    [ Svg.line
                        [ SA.x1 "54"
                        , SA.y1 "40"
                        , SA.x2 "266"
                        , SA.y2 "100"
                        , SA.stroke "rgba(250, 200, 10, 0.35)"
                        , SA.strokeWidth "1.25"
                        , SA.strokeDasharray "4 3"
                        ]
                        []
                    , Svg.line
                        [ SA.x1 "266"
                        , SA.y1 "40"
                        , SA.x2 "54"
                        , SA.y2 "100"
                        , SA.stroke "rgba(56, 189, 248, 0.35)"
                        , SA.strokeWidth "1.25"
                        , SA.strokeDasharray "4 3"
                        ]
                        []
                    ]
                        ++ List.map tile tileCoords
                        ++ [ badge 160 70 "2–8P" Brand.legoYellow Brand.legoBlack ]

        trimmedCode =
            String.trim roomCode

        roomOverlay =
            if String.isEmpty trimmedCode then
                []

            else
                [ Svg.rect
                    [ SA.x "96"
                    , SA.y "114"
                    , SA.width "128"
                    , SA.height "20"
                    , SA.rx "10"
                    , SA.fill Brand.legoYellow
                    ]
                    []
                , Svg.text_
                    [ SA.x "160"
                    , SA.y "128"
                    , SA.textAnchor "middle"
                    , SA.fill Brand.legoBlack
                    , SA.fontSize "10"
                    , SA.fontWeight "800"
                    ]
                    [ Svg.text ("→ " ++ trimmedCode) ]
                ]
    in
    Svg.svg
        [ SA.viewBox "0 0 320 140"
        , SA.width "100%"
        , SA.preserveAspectRatio "xMidYMid meet"
        , SA.class "rounded-xl"
        , Attr.attribute "role" "img"
        , Attr.attribute "aria-label" (T.crewVisualLabel language)
        , Attr.attribute "data-testid" "crew-mode-visual"
        , Attr.attribute "data-mode" modeKey
        ]
        (Svg.title [] [ Svg.text (T.crewVisualLabel language) ]
            :: Svg.rect
                [ SA.x "0"
                , SA.y "0"
                , SA.width "320"
                , SA.height "140"
                , SA.rx "8"
                , SA.fill "#07192c"
                , SA.stroke "rgba(255,255,255,0.10)"
                , SA.strokeWidth "1"
                ]
                []
            :: graticule
            ++ sceneNodes
            ++ roomOverlay
        )


{-| Configuration panel next to World and Crew: rule-of-fourths camera framing,
player-vs-player (P2P) shooting, dynamic vs. always-split hot-seat screen,
unsinkable hull (kid/explorer mode), free island building, sea shanty music,
and a fullscreen toggle button.
-}
viewConfigSection :
    { a
        | language : Language
        , fourthFraming : Bool
        , pvpShooting : Bool
        , dynamicSplit : Bool
        , unsinkableHull : Bool
        , freeBuilding : Bool
        , qualityMode : QualityMode
        , effectiveQuality : QualityTier
        , musicMuted : Bool
        , isFullscreen : Bool
        , xboxConnected : Bool
        , xboxFocus : Maybe ShipyardFocus
        , actions : ShipyardActions msg
    }
    -> Html msg
viewConfigSection cfg =
    let
        language =
            cfg.language

        actions =
            cfg.actions

        fsLabel =
            if cfg.isFullscreen then
                T.exitFullscreenLabel language

            else
                T.fullscreenLabel language

        fsIcon =
            if cfg.isFullscreen then
                FeatherIcons.minimize2

            else
                FeatherIcons.maximize2

        splitLabel =
            if cfg.dynamicSplit then
                T.dynamicSplitLabel language

            else
                T.alwaysSplitLabel language

        musicLabel =
            T.musicLabel language cfg.musicMuted

        musicIcon =
            if cfg.musicMuted then
                MenuIcons.musicOff

            else
                FeatherIcons.music

        framingStatus =
            if cfg.fourthFraming then
                T.fourthFramingLabel language

            else
                T.fourthFramingOffLabel language

        pvpStatus =
            if cfg.pvpShooting then
                T.pvpShootingLabel language

            else
                T.pvpShootingOffLabel language

        tierLabel tier =
            case tier of
                High ->
                    T.qualityHighLabel language

                Balanced ->
                    T.qualityBalancedLabel language

                Low ->
                    T.qualityLowLabel language

        qualityModeLabel =
            case cfg.qualityMode of
                Auto ->
                    T.qualityAutoLabel language

                Fixed tier ->
                    tierLabel tier

        qualityBadge =
            case cfg.qualityMode of
                Auto ->
                    "AUTO"

                Fixed High ->
                    "HI"

                Fixed Balanced ->
                    "MID"

                Fixed Low ->
                    "LOW"

        qualityStatus =
            T.qualityStatusLabel language qualityModeLabel (tierLabel cfg.effectiveQuality)

        qualityFixed =
            not (Quality.isAdaptive cfg.qualityMode)

        statusParts =
            [ framingStatus, pvpStatus, splitLabel, qualityStatus ]
                ++ (if cfg.unsinkableHull then
                        [ T.unsinkableHullLabel language ]

                    else
                        []
                   )
                ++ (if cfg.freeBuilding then
                        [ T.freeBuildingLabel language ]

                    else
                        []
                   )
                ++ (if cfg.isFullscreen then
                        [ T.fullscreenLabel language ]

                    else
                        []
                   )

        statusText =
            String.join " • " statusParts

        configToggle testId msg label active icon target =
            button
                ([ Attr.type_ "button"
                 , onClick msg
                 , Attr.title label
                 , Attr.attribute "aria-label" label
                 , Attr.attribute "aria-pressed"
                    (if active then
                        "true"

                     else
                        "false"
                    )
                 , Attr.attribute "data-testid" testId
                 , Attr.class
                    ("w-11 h-11 shrink-0 flex items-center justify-center rounded-xl border cursor-pointer transition-colors "
                        ++ (if active then
                                "bg-brand-yellow text-brand border-brand-yellow"

                            else
                                "bg-slate-900/80 text-white border-slate-400/30 hover:border-white/50"
                           )
                    )
                 ]
                    ++ focusAttrs (isFocusedTarget cfg target)
                )
                [ icon |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ] ]
    in
    section
        [ Attr.attribute "aria-label" (T.configHeading language)
        , Attr.attribute "data-testid" "config-section"
        , Attr.class "flex flex-row items-stretch gap-3 p-3 rounded-2xl bg-[#0d2235]/95 border border-white/10 w-full h-full md:col-span-2 lg:col-span-1"
        ]
        [ div
            [ Attr.class "flex items-center justify-center select-none shrink-0 pr-3 border-r border-white/10"
            , Attr.attribute "aria-hidden" "true"
            ]
            [ span
                [ Attr.class "text-xs font-black uppercase tracking-widest text-brand-yellow"
                , Attr.style "writing-mode" "vertical-rl"
                , Attr.style "transform" "rotate(180deg)"
                ]
                [ text (T.configHeading language) ]
            ]
        , div
            [ Attr.class "flex-1 flex flex-col justify-between gap-2 min-w-0" ]
            [ div [ Attr.class "flex flex-wrap items-center gap-2", Attr.attribute "data-testid" "config-controls-row" ]
                [ configToggle "fourth-framing-toggle" actions.onToggleFourthFraming (T.fourthFramingLabel language) cfg.fourthFraming MenuIcons.ruleOfFourths FocusFourthFraming
                , configToggle "pvp-shooting-toggle" actions.onTogglePvpShooting (T.pvpShootingLabel language) cfg.pvpShooting MenuIcons.pvpShooting FocusPvpShooting
                , configToggle "dynamic-split-toggle" actions.onToggleDynamicSplit splitLabel cfg.dynamicSplit MenuIcons.dynamicSplit FocusDynamicSplit
                , configToggle "unsinkable-hull-toggle" actions.onToggleUnsinkableHull (T.unsinkableHullLabel language) cfg.unsinkableHull MenuIcons.unsinkableHull FocusUnsinkableHull
                , configToggle "free-building-toggle" actions.onToggleFreeBuilding (T.freeBuildingLabel language) cfg.freeBuilding MenuIcons.freeBuilding FocusFreeBuilding
                , button
                    ([ Attr.type_ "button"
                     , onClick actions.onCycleQualityMode
                     , Attr.title qualityStatus
                     , Attr.attribute "aria-label" qualityStatus
                     , Attr.attribute "aria-pressed"
                        (if qualityFixed then
                            "true"

                         else
                            "false"
                        )
                     , Attr.attribute "data-testid" "quality-mode-toggle"
                     , Attr.class
                        ("h-11 px-3 shrink-0 inline-flex items-center justify-center gap-1.5 rounded-xl border text-xs font-black tracking-wide cursor-pointer transition-colors "
                            ++ (if qualityFixed then
                                    "bg-brand-yellow text-brand border-brand-yellow"

                                else
                                    "bg-slate-900/80 text-white border-slate-400/30 hover:border-white/50"
                               )
                        )
                     ]
                        ++ focusAttrs (isFocusedTarget cfg FocusQualityMode)
                    )
                    [ FeatherIcons.sliders |> FeatherIcons.withSize 16 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]
                    , span [] [ text qualityBadge ]
                    ]
                , configToggle "music-toggle" actions.onToggleMusic musicLabel (not cfg.musicMuted) musicIcon FocusMusic
                , configToggle "fullscreen-toggle" actions.onToggleFullscreen fsLabel cfg.isFullscreen fsIcon FocusFullscreen
                ]
            , div
                [ Attr.class "flex items-center justify-end gap-1.5 pt-1 w-full"
                , Attr.attribute "data-testid" "config-status-row"
                ]
                [ span
                    [ Attr.class "min-h-[32px] px-2 flex items-center text-xs font-medium text-slate-400"
                    ]
                    [ text statusText ]
                ]
            ]
        ]


{-| A written description of the chosen gameplay combination under the crew controls.
-}
viewCrewStatusRow : Language -> PlayMode -> String -> Html msg
viewCrewStatusRow language playMode roomCode =
    let
        desc =
            if not (String.isEmpty (String.trim roomCode)) then
                case language of
                    I18n.Fi ->
                        "Liittymässä huoneeseen: " ++ String.trim roomCode

                    I18n.En ->
                        "Joining room: " ++ String.trim roomCode

            else
                case playMode of
                    SoloPlay ->
                        case language of
                            I18n.Fi ->
                                "Yksinpurjehdus (1 pelaaja)"

                            I18n.En ->
                                "Solo voyage (1 player)"

                    HotSeatTwoPlayer ->
                        case language of
                            I18n.Fi ->
                                "Jaettu ruutu (2 pelaajaa tällä laitteella)"

                            I18n.En ->
                                "Hot-seat split screen (2 players on this device)"

                    OnlineTwoPlayer ->
                        case language of
                            I18n.Fi ->
                                "Verkkopeli: 2 pelaajan huone • Aloita Seikkaile-napilla"

                            I18n.En ->
                                "Online room (2 players) • Press Set sail to host"

                    OnlineGridSession ->
                        case language of
                            I18n.Fi ->
                                "Verkkopeli: 2–8 pelaajan laivue • Aloita Seikkaile-napilla"

                            I18n.En ->
                                "Online fleet (2–8 players) • Press Set sail to host"
    in
    div
        [ Attr.class "flex items-center justify-end gap-1.5 pt-1 w-full"
        , Attr.attribute "data-testid" "crew-status-row"
        ]
        [ span
            [ Attr.class "min-h-[32px] px-2 flex items-center text-xs font-medium text-slate-400"
            ]
            [ text desc ]
        ]


{-| A 44 px yellow icon-only button with its label for screen readers and as
its tooltip.
-}
iconButton : msg -> String -> FeatherIcons.Icon -> Html msg
iconButton msg label icon =
    button
        [ Attr.type_ "button"
        , onClick msg
        , Attr.title label
        , Attr.attribute "aria-label" label
        , Attr.class "w-11 h-11 shrink-0 flex items-center justify-center rounded-lg bg-brand-yellow text-brand cursor-pointer active:brightness-110"
        ]
        [ icon |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ] ]


{-| The camera button next to the room field: it opens the shared QR scanner
(the ship editor's scan button, with its camera icon and dark style), and the
scanned room code fills the field.
-}
scanRoomButton : Language -> msg -> Html msg
scanRoomButton language msg =
    button
        [ Attr.type_ "button"
        , onClick msg
        , Attr.title (T.qrScanButton language)
        , Attr.attribute "aria-label" (T.qrScanButton language)
        , Attr.attribute "data-testid" "crew-scan-qr"
        , Attr.class "w-11 h-11 shrink-0 flex items-center justify-center rounded-lg bg-slate-900/80 border border-slate-400/30 text-white cursor-pointer active:brightness-110"
        ]
        [ FeatherIcons.camera |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ] ]


{-| A small bar of a boat's stat, with its icon; the stat's name is its
tooltip, and its name and value (in per cent of the bar) its text
alternative.
-}
statBar : FeatherIcons.Icon -> String -> Float -> Html msg
statBar icon label v =
    div
        [ Attr.attribute "role" "img"
        , Attr.attribute "aria-label" (label ++ " " ++ String.fromInt (round (clamp 0 1 v * 100)) ++ " %")
        , Attr.title label
        , Attr.class "flex items-center gap-1 w-16 shrink-0 text-slate-300"
        ]
        [ icon |> FeatherIcons.withSize 12 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]
        , div [ Attr.class "flex-1 h-1.5 rounded-full bg-slate-700 overflow-hidden" ]
            [ div [ Attr.class "h-full bg-sky-400 rounded-full", Attr.style "width" (String.fromInt (round (clamp 0 1 v * 100)) ++ "%") ] [] ]
        ]


{-| Shipyard help modal explaining ship choice/building, map options,
multiplayer room sharing and continuing a saved voyage.
-}
viewHelpModal : Language -> Bool -> Bool -> msg -> Html msg
viewHelpModal language xboxConnected isOpen onClose =
    if isOpen then
        div
            [ Attr.class "fixed inset-0 z-50 flex items-center justify-center p-2 sm:p-4"
            ]
            [ div
                [ Attr.class "absolute inset-0 bg-black/75"
                , Attr.attribute "data-testid" "shipyard-help-backdrop"
                , Attr.attribute "aria-hidden" "true"
                , onClick onClose
                ]
                []
            , div
                [ Attr.class "relative max-w-xl w-full max-h-full overflow-y-auto bg-slate-900/95 border border-white/15 rounded-3xl p-4 sm:p-6 shadow-2xl text-white flex flex-col gap-3 sm:gap-4 focus:outline-none"
                , Attr.attribute "data-testid" "shipyard-help-panel"
                , Attr.attribute "role" "dialog"
                , Attr.attribute "aria-modal" "true"
                , Attr.attribute "aria-labelledby" "shipyard-help-title"
                , Attr.tabindex -1
                ]
                [ div [ Attr.class "flex items-center justify-between border-b border-white/10 pb-3" ]
                    [ span [ Attr.class "text-lg font-black tracking-wide flex items-center gap-2", Attr.id "shipyard-help-title" ]
                        [ FeatherIcons.helpCircle |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]
                        , text (T.shipyardHelpTitle language)
                        ]
                    , button
                        [ Attr.type_ "button"
                        , Attr.class "w-11 h-11 rounded-full bg-white/10 flex items-center justify-center active:bg-white/20"
                        , Attr.attribute "data-testid" "shipyard-help-close"
                        , Attr.title (T.closeDialog language)
                        , Attr.attribute "aria-label" (T.closeDialog language)
                        , onClick onClose
                        ]
                        [ XboxHints.smallHintOrIcon xboxConnected BtnB (FeatherIcons.x |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]) ]
                    ]
                , helpRow FeatherIcons.anchor "text-sky-300" "shipyard-help-ships" (T.shipyardShipsHelp language)
                , helpRow FeatherIcons.map "text-amber-300" "shipyard-help-map" (T.shipyardMapHelp language)
                , helpRow FeatherIcons.users "text-emerald-300" "shipyard-help-multiplayer" (T.shipyardMultiplayerHelp language)
                , helpRow FeatherIcons.compass "text-sky-300" "shipyard-help-continue" (T.shipyardContinueHelp language)
                , helpRow FeatherIcons.sliders "text-violet-300" "shipyard-help-controls" (T.shipyardControlsHelp language)
                , helpRow FeatherIcons.shield "text-sky-400" "shipyard-help-privacy" (T.shipyardPrivacyHelp language)
                ]
            ]

    else
        text ""


helpRow : FeatherIcons.Icon -> String -> String -> String -> Html msg
helpRow icon iconClass testId copy =
    div
        [ Attr.class "flex items-center gap-2.5 text-xs text-slate-300 bg-white/5 p-3 rounded-xl border border-white/10"
        , Attr.attribute "data-testid" testId
        ]
        [ icon |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [ SA.class (iconClass ++ " shrink-0"), Attr.attribute "aria-hidden" "true" ]
        , span [] [ text copy ]
        ]
