module Pages.Build exposing
    ( BuilderMode(..)
    , BuilderTab(..)
    , Config
    , Modal(..)
    , Model
    , Msg(..)
    , Outcome(..)
    , PlotCheck(..)
    , PlotConfig
    , ShipCheck(..)
    , StepSize
    , consumeNewFlattens
    , document
    , handleGamepad
    , history
    , hullLocked
    , init
    , initPlot
    , isAwaitingFlatten
    , isShipMode
    , modalKeyDecoder
    , netCost
    , plotChecks
    , plotId
    , previewRequests
    , receiveGeometryFlattenFailed
    , receiveGeometryFlattened
    , resize
    , setFreeBuilding
    , setHistory
    , setLanguage
    , setPlotBudget
    , setShareBase
    , setXboxConnected
    , shipCheckFix
    , shipCheckText
    , shipChecks
    , subscriptions
    , subscriptionsEmbedded
    , tickGamepad
    , topModal
    , update
    , view
    )

{-| The ship editor (`Pages.Build`): a Brick Play builder for one ship, matching
Brick Racer's builder experience.

Includes the 3D builder `Studio.Core`, the parts dock with colour palette, recent
parts and base lock toggle, starter hulls drawer (`BasesTab`, which also opens
a pasted or scanned build link / LDraw text), share dialog (`ShareTab`), and
live seaworthiness & rigging evaluation
drawer (`ReviewTab`) with one-tap helpers and hints to add masts, sails, cannons,
and deck fittings.

The build is saved as it changes into the build history (`Game.BuildHistory`,
kept in localStorage by `main.js` through `Ports.saveBuildHistory`): a short
while after each edit, when the page is hidden (a phone switching apps or
discarding the tab), when the hulls drawer opens, before another hull or build
replaces it, and when the player finishes. The hulls drawer lists the saved
builds under the starter hulls, so a build replaced or lost to a reload is one
tap away. Hull cards and saved builds show pictures from the shared thumbnail
pipeline (`Game.ModelPreview`, `Ports.requestModelThumbnails`).

The top bar holds only icons, matching Brick Racer:

  - Left: "Use this ship" (`FeatherIcons.check`)
  - Center: three tabs — Starter hulls (`FeatherIcons.anchor`), Share
    (`FeatherIcons.share2`, a modal dialog), and Evaluation (`FeatherIcons.award`)
  - Right: "Show the whole ship" (`FeatherIcons.maximize`)

A build moves between devices by QR code (`Sails.QrShare`): the share dialog
shows the build link as a QR code from the start (unless the link is too long
for one), next to the link to copy and a BrickLink Studio `.io` download. The
hulls drawer opens the camera of the shared runtime (`OpenQrScanner`,
`GamePorts.openQrScanner`; `Main` hands the scanned text back as
`ScannedCode`), reads a build from the clipboard (`PasteFromClipboard`,
`Ports.readClipboard`) and has a text field for a pasted link or LDraw text;
all three open the build like a pasted link.

Modal dialogs (`Modal`, now the share dialog) are drawn by `modalFrame`: a
shade over the whole editor that takes every tap outside the dialog and closes
it, a close (X) button, and the Escape key (`modalKeyDecoder`, subscribed
while a dialog is open) closing the topmost one (`CloseModal`).

-}

import Browser.Dom as Dom
import Browser.Events
import DesignTokens.Colors as Brand
import Dict exposing (Dict)
import FeatherIcons
import Game.BuildHistory as BuildHistory exposing (History)
import Game.Gamepad as Gamepad
import Game.Modal as Modal
import Game.ModelPreview as ModelPreview
import Game.MoveMode as MoveMode exposing (StepSize(..))
import Game.PartLoading as PartLoading
import Game.Ports as GamePorts
import Game.QrShare as SharedQr
import Game.XboxHints as XboxHints exposing (Button(..))
import Html exposing (Html, button, div, h3, input, span, text, textarea)
import Html.Attributes as Attr
import Html.Events exposing (onClick, onInput, onMouseLeave)
import Http
import I18n exposing (Language(..))
import Json.Decode as Decode
import LDraw.ColorData as ColorData
import LDraw.Colors as Colors
import LDraw.Document as Document exposing (Document)
import LDraw.Parser as Parser
import LDraw.Resolve as Resolve exposing (PartCache, ResolverConfig)
import LDraw.Writer as Writer
import Math.Matrix4 as Mat4
import Math.Vector3 as Vec3 exposing (vec3)
import Ports
import Process
import Render.Scene exposing (Scene)
import Sails.Analyze as Analyze
import Sails.BuilderDock as BuilderDock
import Sails.DockFloor as DockFloor
import Sails.Editor as Editor exposing (Base, PartEntry)
import Sails.I18n as T
import Sails.Ingest as Ingest
import Sails.QrShare as QrShare
import Sails.ShipMesh as ShipMesh
import Set exposing (Set)
import Studio.Colours as Colours
import Studio.Core as Core
import Studio.Shortcuts as StudioShortcuts exposing (TurnDirection(..))
import Task
import Time
import UI.PartCard as PartCard
import Viewport


{-| Tabs available within the ship builder experience (matching Brick Racer).
-}
type BuilderTab
    = BuildBricksTab
    | AllBricksTab
    | BasesTab
    | BuildingsTab
    | ShareTab
    | ReviewTab


{-| The modal dialogs of the builder, which block the editor while open (see
`modalFrame`). The tabs not listed here are drawers that leave it usable.
-}
type Modal
    = ShareModal
    | HelpModal


{-| Configuration passed when opening the builder.
-}
type alias Config =
    { ldrawBase : String
    , ldrawFallbackBase : String
    , supportsPointerEvents : Bool
    , language : Language
    , width : Int
    , height : Int
    }


{-| Configuration for building on an island plot (`1 coin = 1 brick`).
-}
type alias PlotConfig =
    { plotId : String
    , budgetCoins : Int
    , existingBricks : Int
    , footprintStuds : ( Int, Int )
    , maxHeightPlates : Int
    }


{-| Whether the builder is editing a ship on a starter hull or a building on
an island plot.
-}
type BuilderMode
    = ShipMode Base
    | PlotMode PlotConfig


{-| Editor state: the studio, the hull it stands on (locked while it is still
one grouped piece, see `hullLocked`), the colour for new parts, the part
pictures received so far (by `PartCard.thumbnailKey`), the active drawer tab (`catalogOpen` and `hullsOpen`
stay in sync with `activeTab`), the catalog filter, paste buffer, and the
palette row (`activePart` and `recentParts`).

The build history: the saved builds (`history`), the clock (ms, refreshed
by `ClockTick` and each autosave), the editing session saves go to
(`session`, `Nothing` until the next save starts a new one; `lastSession` is
the newest session id used), the edit counter the autosave debounce checks
(`revision`), the build link of the build as last saved (`savedCode`), and
the pictures of hulls (`"hull:" ++ id`) and saved builds (by build link) in
`previews`.

The QR code of the build while the share dialog shows it (`shareQr`: the
link and its code, made again after each autosave), whether its link was
copied (`shareCopied`), and the page the link opens (`shareBase`, `Main` sets
it with `setShareBase`).

The movement mode (`moveMode`): the selection when it opened (`OpenMoveMode`),
or `Nothing` while the normal toolbar shows. It closes (`CloseMoveMode`) when
the selection changes or another drawer opens. `stepSize` is the distance its
moves take (`StepSize`), back to `Stud` whenever the mode closes.

-}
type alias Model =
    { studio : Core.Model
    , mode : BuilderMode
    , base : Base
    , colour : Int
    , language : Language
    , width : Int
    , height : Int
    , thumbnails : Dict String String
    , notice : Maybe String
    , activeTab : BuilderTab
    , catalogOpen : Bool
    , hullsOpen : Bool
    , catalogFilter : String
    , pasteText : String
    , pasteError : Maybe String
    , activePart : String
    , recentParts : List String
    , dockResolver : ResolverConfig
    , dockParts : PartCache
    , dockScene : Maybe Scene
    , history : History
    , clock : Int
    , session : Maybe Int
    , lastSession : Int
    , revision : Int
    , savedCode : String
    , previews : Dict String String
    , shareQr : Maybe ( String, SharedQr.QrCode )
    , shareCopied : Bool
    , shareBase : String
    , moveMode : Maybe (Set Int)
    , stepSize : StepSize
    , lastTap : Maybe MoveMode.LastTap
    , helpOpen : Bool
    , xboxConnected : Bool
    , drawerCursor : Int
    , awaitingFlatten : Bool
    , newFlattenCount : Int
    , freeBuilding : Bool
    , lastSelectedIds : Set Int
    , gamepadRepeat : Maybe GamepadRepeat
    , yButtonState : YButtonState
    }


type RepeatSource
    = FromStick
    | FromDPad


type RepeatDir
    = RepeatLeft
    | RepeatRight
    | RepeatUp
    | RepeatDown


type alias GamepadRepeat =
    { source : RepeatSource
    , dir : RepeatDir
    , remaining : Float
    }


type YButtonState
    = YIdle
    | YHeld { usedChord : Bool }


repeatInitialDelay : Float
repeatInitialDelay =
    0.32


repeatInterval : Float
repeatInterval =
    0.11


{-| Step size of the movement mode (`Game.MoveMode.StepSize`).
-}
type alias StepSize =
    MoveMode.StepSize


{-| Editor messages.
-}
type Msg
    = StudioMsg Core.Msg
    | PickColour Int
    | AddPart String
    | AddPartList (List String)
    | AddPartInColour Int String
    | SelectPlacements (List Int)
    | RemovePlacements (List Int)
    | Turn TurnDirection
    | Raise
    | Lower
    | DeleteSelected
    | DuplicateSelected
    | CopySelected
    | PasteSelected
    | Undo
    | Redo
    | FitView
    | Finish
    | Leave
    | ThumbnailLoaded { file : String, color : Int, url : String }
    | SelectTab BuilderTab
    | ToggleCatalog
    | ToggleHulls
    | SelectHull Base
    | PasteTextChanged String
    | SubmitPaste
    | CopyBuildCode
    | CatalogFilterChanged String
    | PaletteLeft
    | CanvasTapped
    | DockPartFetched String (Result Http.Error String)
    | ClockTick Time.Posix
    | AutoSave Int Time.Posix
    | PageVisibility Browser.Events.Visibility
    | RestoreBuild BuildHistory.Entry
    | RemoveBuild String
    | ModelPreviewLoaded { key : String, url : String }
    | OpenQrScanner
    | ScannedCode String
    | ScannerFailed String
    | PasteFromClipboard
    | ClipboardPasted String
    | ClipboardFailed String
    | DownloadIo
    | CloseModal
    | OpenMoveMode
    | CloseMoveMode
    | MoveSelected StudioShortcuts.NudgeDirection
    | SetStepSize StepSize
    | TapTimed Time.Posix
    | FocusSettled
    | ToggleHelp


{-| What the editor asks `Main` to do after an update.
-}
type Outcome
    = Stay
    | Quit
    | Finished Document


{-| Open the editor on a build that stands on the hull `base` (a starter
document, or a build made on it earlier).
-}
init :
    Config
    -> Base
    -> Document
    -> ( Model, Cmd Msg )
init config base doc =
    initWithMode config (ShipMode base) base doc


{-| Open the editor in island plot mode on a 6x6 locked foundation baseplate,
starting from `maybeDoc` (or an empty foundation when `Nothing`).
-}
initPlot :
    Config
    -> PlotConfig
    -> Maybe Document
    -> ( Model, Cmd Msg )
initPlot config plotConfig maybeDoc =
    let
        base =
            Editor.plotBaseFor plotConfig.footprintStuds
    in
    initWithMode config
        (PlotMode plotConfig)
        base
        (Maybe.withDefault base.document maybeDoc)


initWithMode :
    Config
    -> BuilderMode
    -> Base
    -> Document
    -> ( Model, Cmd Msg )
initWithMode config mode base doc =
    let
        ( studio, studioCmd ) =
            Core.init
                { ldrawBase = config.ldrawBase
                , ldrawFallbackBase = config.ldrawFallbackBase
                , defaultModelUrl = ""
                , initialHash = ""
                , supportsPointerEvents = config.supportsPointerEvents
                , document = doc
                , gridStep = Just 20
                , rotateStep = Just 90
                , snapDistance = Just 24.0
                , collisionMode = Nothing
                }
                |> Tuple.mapFirst
                    (Core.setGizmoStyle Core.NoGizmo
                        -- As in Brick Play & Brick Racer: one finger (or a left drag) on a part
                        -- moves it, on empty space pans; two fingers or a right drag orbit.
                        >> Core.setDragMode (Core.DragPartsOrPan Core.OneFingerPans)
                        >> Core.setTwoFingerOrbits True
                        >> Core.setGlueEditable False
                        >> Core.setNudgeSteps MoveMode.builderNudgeSteps
                    )

        ( fittedStudio, fitCmd ) =
            Core.fitView studio

        model =
            { studio = fittedStudio
            , mode = mode
            , base = base
            , colour = Editor.defaultColour
            , language = config.language
            , width = config.width
            , height = config.height
            , thumbnails = Dict.empty
            , notice = Nothing
            , activeTab = BuildBricksTab
            , catalogOpen = False
            , hullsOpen = False
            , catalogFilter = ""
            , pasteText = ""
            , pasteError = Nothing
            , activePart = "3001.dat"
            , recentParts =
                case mode of
                    PlotMode _ ->
                        initialPlotRecentParts

                    ShipMode _ ->
                        initialRecentParts
            , dockResolver = PartLoading.resolverFromFlags config
            , dockParts = Resolve.initCache
            , dockScene = Nothing
            , history = BuildHistory.empty
            , clock = 0
            , session = Nothing
            , lastSession = 0
            , revision = 0
            , savedCode = ""
            , previews = Dict.empty
            , shareQr = Nothing
            , shareCopied = False
            , shareBase = QrShare.defaultShareBase
            , moveMode = Nothing
            , stepSize = Stud
            , lastTap = Nothing
            , helpOpen = False
            , xboxConnected = False
            , drawerCursor = 0
            , awaitingFlatten = False
            , newFlattenCount = 0
            , freeBuilding = False
            , lastSelectedIds = Set.empty
            , gamepadRepeat = Nothing
            , yButtonState = YIdle
            }

        ( sized, sizeCmd ) =
            resize config.width config.height model

        ( docked, dockCmd ) =
            case mode of
                ShipMode _ ->
                    requestDockParts sized

                PlotMode _ ->
                    ( sized, Cmd.none )
    in
    ( docked
    , Cmd.batch
        [ Cmd.map StudioMsg studioCmd
        , Cmd.map StudioMsg fitCmd
        , sizeCmd
        , dockCmd

        -- The hull pictures are asked for as soon as the hulls are known, not
        -- only when the drawer opens, so the cards are live when it does.
        , case mode of
            ShipMode _ ->
                sendPreviewRequests docked

            PlotMode _ ->
                Cmd.none
        , requestThumbnails docked
        , Task.perform ClockTick Time.now
        ]
    )


{-| The saved builds, newest first.
-}
history : Model -> History
history model =
    model.history


{-| Hand the editor the saved builds (opening it, or once `main.js` has read
them from localStorage).
-}
setHistory : History -> Model -> Model
setHistory saved model =
    { model | history = saved }


{-| Whether the editor builds a ship on a starter hull. Only ship builds are
kept in the build history; a building on a plot is not.
-}
isShipMode : Model -> Bool
isShipMode model =
    not (isPlotMode model)


{-| Fetch the parts of the harbour (`Sails.BuilderDock`) that are still
missing, and build its mesh once they are all in. Called at start-up and
after every fetched dock part. The harbour has a part cache of its own and
never touches the build's document.
-}
requestDockParts : Model -> ( Model, Cmd Msg )
requestDockParts model =
    case model.dockScene of
        Just _ ->
            ( model, Cmd.none )

        Nothing ->
            let
                progress =
                    ShipMesh.partProgress BuilderDock.document model.dockParts
            in
            if List.isEmpty progress.needed && progress.inFlight == 0 then
                ( { model | dockScene = Just (ShipMesh.buildScenery 1.0 BuilderDock.document model.dockParts).scene }
                , Cmd.none
                )

            else
                ( { model | dockParts = Resolve.markLoading progress.needed model.dockParts }
                , PartLoading.fetchParts model.dockResolver DockPartFetched progress.needed
                )


{-| The build as it stands.
-}
document : Model -> Document
document model =
    Core.getDocument model.studio


{-| Follow a change of the window size.
-}
resize : Int -> Int -> Model -> ( Model, Cmd Msg )
resize width height model =
    let
        sized =
            { model | width = width, height = height }

        ( next, cmd ) =
            runCore (Core.update (Core.ViewportMsg (Viewport.WindowResize width (canvasHeight sized)))) sized
    in
    ( next, cmd )


{-| Follow a change of the language.
-}
setLanguage : Language -> Model -> Model
setLanguage language model =
    { model | language = language }


{-| The page a shared build link opens (the app's own address, from the
`baseUrl` flag); an empty one keeps the public site.
-}
setShareBase : String -> Model -> Model
setShareBase base model =
    if String.isEmpty (String.trim base) then
        model

    else
        { model | shareBase = base }


{-| Return the plot id when editing an island plot, or `Nothing` in ship mode.
-}
plotId : Model -> Maybe String
plotId model =
    case model.mode of
        PlotMode cfg ->
            Just cfg.plotId

        ShipMode _ ->
            Nothing


{-| Update the available coin budget while a plot builder is open (for instance
after the other hot-seat player finishes or buys in shared world state).
-}
setPlotBudget : Int -> Model -> Model
setPlotBudget coins model =
    case model.mode of
        PlotMode cfg ->
            { model | mode = PlotMode { cfg | budgetCoins = max 0 coins } }

        ShipMode _ ->
            model


{-| Enable or disable Free Island Building (skip coin budget checks in `PlotMode`).
-}
setFreeBuilding : Bool -> Model -> Model
setFreeBuilding enabled model =
    { model | freeBuilding = enabled }


{-| Whether this builder instance currently has an outstanding geometry flatten request.
-}
isAwaitingFlatten : Model -> Bool
isAwaitingFlatten model =
    model.awaitingFlatten


{-| Return and clear the count of new flatten requests emitted during the most recent step.
-}
consumeNewFlattens : Model -> ( Int, Model )
consumeNewFlattens model =
    ( model.newFlattenCount, { model | newFlattenCount = 0 } )


{-| Deliver a geometry flatten result to this builder instance (used when multiple
split-screen builders are active and `Main` routes worker responses).
-}
receiveGeometryFlattened : String -> Model -> ( Model, Cmd Msg, Outcome )
receiveGeometryFlattened payload model =
    update (StudioMsg (Core.geometryFlattened payload)) { model | awaitingFlatten = False }


{-| Deliver a geometry flatten failure to this builder instance.
-}
receiveGeometryFlattenFailed : String -> Model -> ( Model, Cmd Msg, Outcome )
receiveGeometryFlattenFailed err model =
    update (StudioMsg (Core.geometryFlattenFailed err)) { model | awaitingFlatten = False }


{-| The parts of the palette row before the player adds any: a hull brick, a
plate, a slope, a deck tile, a mast, a sail and a cannon.
-}
initialRecentParts : List String
initialRecentParts =
    [ "3001.dat", "3020.dat", "3039.dat", "3068b.dat", "3957a.dat", "2335.dat", "32828.dat" ]


{-| The parts of the palette row in plot building mode (architectural bricks,
plates, slopes and tiles, without masts, sails or cannons).
-}
initialPlotRecentParts : List String
initialPlotRecentParts =
    [ "3001.dat", "3004.dat", "3020.dat", "3039.dat", "3068b.dat", "3005.dat", "3022.dat" ]


{-| Net brick cost in gold coins (`1 brick = 1 coin`) relative to the plot's
existing bricks. Negative when bricks are removed from an existing building
(refund). Always `0` in `ShipMode`.
-}
netCost : Model -> Int
netCost model =
    case model.mode of
        ShipMode _ ->
            0

        PlotMode plot ->
            Editor.brickCount (Core.getDocument model.studio) - plot.existingBricks


{-| How many parts the palette row shows.
-}
paletteSize : Int
paletteSize =
    7


{-| Move the active part to the front of the palette row. The row keeps its
order while the player taps the same card again, and this runs once the
player has moved on.
-}
commitRecent : Model -> Model
commitRecent model =
    { model
        | recentParts =
            (model.activePart :: List.filter (\f -> f /= model.activePart) model.recentParts)
                |> List.take paletteSize
    }


{-| Set the active drawer tab and keep `catalogOpen` and `hullsOpen` in sync.
-}
setTab : BuilderTab -> Model -> Model
setTab tab model =
    { model
        | activeTab = tab
        , catalogOpen = tab == AllBricksTab
        , hullsOpen = tab == BasesTab
        , notice = Nothing
        , shareQr =
            if tab == ShareTab then
                Just (shareQrOf model)

            else
                Nothing
        , shareCopied = False
        , helpOpen = False
    }


{-| Toggle a drawer tab: pressing the active tab's button closes it back to
`BuildBricksTab`.
-}
toggleTab : BuilderTab -> Model -> Model
toggleTab tab model =
    if model.activeTab == tab then
        setTab BuildBricksTab model

    else
        setTab tab model


{-| Messages that mean the player has moved on from the palette card they
tapped.
-}
endsPaletteTap : Msg -> Bool
endsPaletteTap msg =
    case msg of
        SelectTab _ ->
            True

        ToggleCatalog ->
            True

        ToggleHulls ->
            True

        SelectHull _ ->
            True

        PaletteLeft ->
            True

        CanvasTapped ->
            True

        PickColour _ ->
            True

        Turn _ ->
            True

        Raise ->
            True

        Lower ->
            True

        DeleteSelected ->
            True

        DuplicateSelected ->
            True

        CopySelected ->
            True

        PasteSelected ->
            True

        Undo ->
            True

        Redo ->
            True

        FitView ->
            True

        OpenMoveMode ->
            True

        CloseMoveMode ->
            True

        MoveSelected _ ->
            True

        SetStepSize _ ->
            True

        _ ->
            False


{-| Handle an editor message. Any change of drawer tab changes the height of
the 3D view, so the studio is resized whenever it does.
-}
update : Msg -> Model -> ( Model, Cmd Msg, Outcome )
update msg model =
    let
        shouldCommit =
            case msg of
                AddPart file ->
                    file /= model.activePart

                AddPartInColour _ file ->
                    file /= model.activePart

                _ ->
                    endsPaletteTap msg

        ( next, cmd, outcome ) =
            updateModel msg
                (if shouldCommit then
                    commitRecent model

                 else
                    model
                )

        ( saved, saveCmd ) =
            scheduleAutoSave model (rememberSelection (keepMoveMode model next))

        focusShareCmd =
            if saved.activeTab == ShareTab && model.activeTab /= ShareTab then
                Task.attempt (\_ -> FocusSettled) (Dom.focus "build-share-dialog")

            else if model.activeTab == ShareTab && saved.activeTab /= ShareTab then
                Task.attempt (\_ -> FocusSettled) (Dom.focus "build-share-tab-btn")

            else
                Cmd.none
    in
    if saved.activeTab /= model.activeTab || saved.catalogOpen /= model.catalogOpen || saved.hullsOpen /= model.hullsOpen then
        let
            ( resized, resizeCmd ) =
                runCore (Core.update (Core.ViewportMsg (Viewport.WindowResize saved.width (canvasHeight saved)))) saved
        in
        ( resized, Cmd.batch [ cmd, saveCmd, resizeCmd, requestPreviews resized, focusShareCmd ], outcome )

    else
        ( saved, Cmd.batch [ cmd, saveCmd, focusShareCmd ], outcome )


{-| How long the build must stay unchanged before it is saved.
-}
autoSaveDelay : Float
autoSaveDelay =
    1500


{-| After an edit, save the build once it has stayed unchanged for
`autoSaveDelay` (each edit bumps `revision`, so only the last one saves).
-}
scheduleAutoSave : Model -> Model -> ( Model, Cmd Msg )
scheduleAutoSave before after =
    if Core.getDocument after.studio /= Core.getDocument before.studio then
        let
            revision =
                after.revision + 1
        in
        ( { after | revision = revision }
        , Process.sleep autoSaveDelay
            |> Task.andThen (\_ -> Time.now)
            |> Task.perform (AutoSave revision)
        )

    else
        ( after, Cmd.none )


{-| Whether the build has anything on it beyond the bare starter hull.
-}
hasOwnParts : Model -> Bool
hasOwnParts model =
    let
        doc =
            Core.getDocument model.studio
    in
    not (Editor.baseIntact model.base doc && List.length (Document.flattenedPlacements doc) <= model.base.partCount)


{-| Save the build as it stands into the history, in the current session (a
new one when there is none), and store the history. A bare starter hull is
not saved. A building is saved into the building editor's own history (see
`persistHistory`), never into the ships'.
-}
saveBuild : Model -> ( Model, Cmd Msg )
saveBuild model =
    if not (hasOwnParts model) then
        ( model, Cmd.none )

    else
        let
            doc =
                Core.getDocument model.studio

            sessionId =
                case model.session of
                    Just id ->
                        id

                    Nothing ->
                        max model.clock (model.lastSession + 1)

            code =
                Ingest.encodeShipLink doc

            saved =
                BuildHistory.record
                    { code = code
                    , base = model.base.id
                    , parts = List.length (Document.flattenedPlacements doc)
                    , savedAt = model.clock
                    , session = sessionId
                    }
                    model.history

            next =
                { model | session = Just sessionId, lastSession = max sessionId model.lastSession, savedCode = code }
        in
        if saved == model.history then
            ( next, Cmd.none )

        else
            ( { next | history = saved }, persistHistory model saved )


{-| Save the build and start a new session, so later edits are saved as a
new entry (and the saved one stays in the history).
-}
saveSnapshot : Model -> ( Model, Cmd Msg )
saveSnapshot model =
    saveBuild model |> Tuple.mapFirst (\m -> { m | session = Nothing })


{-| Store a build history in localStorage: the ships' history for the ship
editor, the buildings' history for the building editor (`main.js` keeps the two
under separate keys).
-}
persistHistory : Model -> History -> Cmd Msg
persistHistory model saved =
    if isShipMode model then
        Ports.saveBuildHistory (BuildHistory.toJson saved)

    else
        Ports.savePlotHistory (BuildHistory.toJson saved)


{-| The picture requests the hulls drawer still needs: every starter hull and
every saved build without a picture yet (one already known is never asked for
again). Asked for when the editor opens and again whenever the drawer opens.
-}
previewRequests : Model -> List ModelPreview.Request
previewRequests model =
    let
        hulls =
            (if isShipMode model then
                Editor.bases

             else
                []
            )
                |> List.filter (\b -> not (Dict.member (hullPreviewKey b) model.previews))
                |> List.map (\b -> ModelPreview.request (hullPreviewKey b) b.document)

        builds =
            List.filter (savedHere model) (BuildHistory.entries model.history)
                |> List.filter (\e -> not (Dict.member e.code model.previews))
                |> List.filterMap
                    (\e ->
                        Ingest.decodeShipInput Nothing e.code
                            |> Result.toMaybe
                            |> Maybe.map (\decoded -> ModelPreview.request e.code decoded.document)
                    )
    in
    hulls ++ builds


requestPreviews : Model -> Cmd Msg
requestPreviews model =
    if model.activeTab == BasesTab || model.activeTab == BuildingsTab then
        sendPreviewRequests model

    else
        Cmd.none


sendPreviewRequests : Model -> Cmd Msg
sendPreviewRequests model =
    case previewRequests model of
        [] ->
            Cmd.none

        requests ->
            Ports.requestModelThumbnails requests


hullPreviewKey : Base -> String
hullPreviewKey base =
    "hull:" ++ base.id


updateModel : Msg -> Model -> ( Model, Cmd Msg, Outcome )
updateModel msg model =
    let
        stay ( m, c ) =
            ( m, c, Stay )
    in
    case msg of
        StudioMsg studioMsg ->
            let
                ( next, cmd, events ) =
                    if releasesHull studioMsg model then
                        runStudio False (Core.update studioMsg) model

                    else
                        runCoreEvents (Core.update studioMsg) model
            in
            if List.any isDoubleClick events then
                stay ( openMoveMode next, cmd )

            else if List.any isTap events then
                -- A touch tap: the time decides whether it is the second tap of
                -- a double-tap (`TapTimed`).
                ( next, Cmd.batch [ cmd, Task.perform TapTimed Time.now ], Stay )

            else
                stay ( next, cmd )

        PickColour code ->
            let
                picked =
                    { model | colour = code, notice = Nothing }

                baseBlocksRecolor =
                    not (isPlotMode model) && baseSelected model
            in
            if Core.hasSelection model.studio && not baseBlocksRecolor then
                let
                    ( next, cmd ) =
                        runCore (Core.recolorSelection code) picked
                in
                ( next, Cmd.batch [ cmd, requestThumbnails next ], Stay )

            else if Core.hasSelection model.studio && baseBlocksRecolor then
                ( { picked | notice = Just (keepBaseColours model.language) }, requestThumbnails picked, Stay )

            else
                ( picked, requestThumbnails picked, Stay )

        AddPart file ->
            addPartIn model.colour file model

        AddPartInColour colour file ->
            addPartIn colour file model

        AddPartList files ->
            List.foldl
                (\file ( acc, accCmd, _ ) ->
                    let
                        ( added, addCmd, _ ) =
                            updateModel (AddPart file) acc
                    in
                    ( added, Cmd.batch [ accCmd, addCmd ], Stay )
                )
                ( model, Cmd.none, Stay )
                files

        SelectPlacements ids ->
            stay (selectPlacements ids (setTab BuildBricksTab model))

        RemovePlacements ids ->
            let
                doc =
                    Core.getDocument model.studio

                removable =
                    Document.mainPlacements doc
                        |> List.filter
                            (\p ->
                                List.member p.id ids
                                    && not (Document.isSubmodelReference p doc)
                                    && not (isLockedBase model p)
                            )
                        |> List.map .id

                kept =
                    List.filter (\id -> not (List.member id removable)) ids

                closed =
                    setTab BuildBricksTab model
            in
            if List.isEmpty removable then
                stay (selectPlacements ids closed)

            else
                let
                    ( selected, selectCmd ) =
                        runCore (Core.update (Core.Select (Set.fromList removable))) closed

                    ( removed, removeCmd ) =
                        runCore Core.deleteSelection selected

                    ( shown, showCmd ) =
                        if List.isEmpty kept then
                            ( removed, Cmd.none )

                        else
                            selectPlacements kept removed
                in
                ( shown, Cmd.batch [ selectCmd, removeCmd, showCmd ], Stay )

        Turn direction ->
            stay (runCore (Core.turnSelected direction) model)

        Raise ->
            stay (runCore Core.raiseSelected model)

        Lower ->
            stay (runCore Core.lowerSelected model)

        CopySelected ->
            stay (runCore (\studio -> ( Core.copySelection studio, Cmd.none, [] )) model)

        PasteSelected ->
            stay (runCore Core.pasteClipboard model)

        DeleteSelected ->
            if baseSelected model then
                ( { model | notice = Just (lockedBaseNotice model) }, Cmd.none, Stay )

            else
                stay (runCore Core.deleteSelection model)

        DuplicateSelected ->
            if baseSelected model then
                ( { model | notice = Just (lockedBaseNotice model) }, Cmd.none, Stay )

            else
                stay (runCore Core.duplicateSelection model)

        Undo ->
            stay (runCore Core.undo model)

        Redo ->
            stay (runCore Core.redo model)

        OpenMoveMode ->
            ( openMoveMode model, Cmd.none, Stay )

        TapTimed posix ->
            let
                res =
                    MoveMode.recordTap (isLockedBase model) model.studio (Time.posixToMillis posix) model.lastTap
            in
            case res.opened of
                Just opened ->
                    ( { model | moveMode = Just opened, lastTap = res.lastTap }, Cmd.none, Stay )

                Nothing ->
                    ( { model | lastTap = res.lastTap }, Cmd.none, Stay )

        CloseMoveMode ->
            ( closeMoveMode model, Cmd.none, Stay )

        MoveSelected direction ->
            if model.moveMode /= Nothing && canMove model then
                stay (runCore (MoveMode.withoutLockedBase (isLockedBase model) (MoveMode.moveSelected model.stepSize direction)) model)

            else
                ( model, Cmd.none, Stay )

        FocusSettled ->
            ( model, Cmd.none, Stay )

        ToggleHelp ->
            ( { model | helpOpen = not model.helpOpen }, Cmd.none, Stay )

        SetStepSize size ->
            if model.moveMode /= Nothing then
                ( { model | stepSize = size, studio = Core.setFineMove (size == Bit) model.studio }, Cmd.none, Stay )

            else
                ( model, Cmd.none, Stay )

        FitView ->
            let
                ( studio, cmd ) =
                    Core.fitView model.studio
            in
            ( { model | studio = studio }, Cmd.map StudioMsg cmd, Stay )

        Finish ->
            case model.mode of
                PlotMode plot ->
                    let
                        checks =
                            plotChecks plot (Core.getDocument model.studio)
                    in
                    if not (List.isEmpty checks) then
                        ( { model | notice = Just (plotBlockedText model.language checks) }, Cmd.none, Stay )

                    else
                        let
                            ( saved, saveCmd ) =
                                saveSnapshot model
                        in
                        ( saved, saveCmd, Finished (Core.getDocument model.studio) )

                ShipMode _ ->
                    let
                        ( saved, saveCmd ) =
                            saveSnapshot model
                    in
                    ( saved, saveCmd, Finished (Core.getDocument model.studio) )

        Leave ->
            ( model, Cmd.none, Quit )

        ThumbnailLoaded thumb ->
            ( { model | thumbnails = Dict.insert (PartCard.thumbnailKey thumb.file thumb.color) thumb.url model.thumbnails }
            , Cmd.none
            , Stay
            )

        SelectTab tab ->
            stay (openTab tab model)

        ToggleCatalog ->
            ( toggleTab AllBricksTab model, Cmd.none, Stay )

        ToggleHulls ->
            stay (openTab BasesTab model)

        SelectHull base ->
            if base.id == model.base.id then
                ( setTab BuildBricksTab model, Cmd.none, Stay )

            else
                -- The build is saved first: a tap on another hull starts a new
                -- build, and the old one stays in the history below the hulls.
                let
                    ( saved, saveCmd ) =
                        saveSnapshot model

                    ( loaded, loadCmd ) =
                        loadBuild base base.document saved
                in
                ( loaded, Cmd.batch [ saveCmd, loadCmd ], Stay )

        RestoreBuild entry ->
            if entry.code == Ingest.encodeShipLink (Core.getDocument model.studio) then
                -- Already the build on the dock.
                ( setTab BuildBricksTab model, Cmd.none, Stay )

            else
                case Ingest.decodeShipInput Nothing entry.code of
                    Ok decoded ->
                        case overBudgetNotice model decoded.document of
                            Just text ->
                                ( { model | notice = Just text }, Cmd.none, Stay )

                            Nothing ->
                                let
                                    ( saved, saveCmd ) =
                                        saveSnapshot model

                                    base =
                                        if isShipMode model then
                                            Editor.bases
                                                |> List.filter (\b -> b.id == entry.base)
                                                |> List.head
                                                |> Maybe.withDefault (Editor.baseOf decoded.document |> Maybe.withDefault model.base)

                                        else
                                            -- A building stays on the plot it was saved for (the list shows only those).
                                            model.base

                                    ( loaded, loadCmd ) =
                                        loadBuild base decoded.document saved
                                in
                                ( { loaded | notice = Just (T.buildHistoryRestored model.language), savedCode = entry.code }
                                , Cmd.batch [ saveCmd, loadCmd ]
                                , Stay
                                )

                    Err _ ->
                        -- Cannot be read any more: drop it from the list.
                        let
                            pruned =
                                BuildHistory.remove entry.code model.history
                        in
                        ( { model | history = pruned }, persistHistory model pruned, Stay )

        RemoveBuild code ->
            let
                pruned =
                    BuildHistory.remove code model.history
            in
            ( { model | history = pruned }, persistHistory model pruned, Stay )

        ClockTick now ->
            ( { model | clock = Time.posixToMillis now }, Cmd.none, Stay )

        AutoSave revision now ->
            let
                ticked =
                    { model | clock = Time.posixToMillis now }
            in
            if revision == model.revision then
                stay (saveBuild (refreshShareQr ticked))

            else
                ( ticked, Cmd.none, Stay )

        PageVisibility Browser.Events.Hidden ->
            -- A phone may discard a hidden tab: save what is there now.
            stay (saveBuild model)

        PageVisibility Browser.Events.Visible ->
            ( model, Cmd.none, Stay )

        ModelPreviewLoaded picture ->
            ( { model | previews = Dict.insert picture.key picture.url model.previews }, Cmd.none, Stay )

        PasteTextChanged textVal ->
            ( { model | pasteText = textVal, pasteError = Nothing }, Cmd.none, Stay )

        CopyBuildCode ->
            ( { model | shareCopied = model.activeTab == ShareTab }
            , GamePorts.copyShareUrl (Ingest.encodeShipLink (Core.getDocument model.studio))
            , Stay
            )

        SubmitPaste ->
            stay (importPasted model.pasteText model)

        PasteFromClipboard ->
            ( { model | pasteError = Nothing, notice = Nothing }, Ports.readClipboard (), Stay )

        ClipboardPasted raw ->
            if String.isEmpty (String.trim raw) then
                ( { model | pasteError = Just (T.clipboardEmpty model.language) }, Cmd.none, Stay )

            else
                -- The same path as the text field: the clipboard text is put
                -- there, so a build that cannot be read stays to be fixed.
                stay (importPasted raw { model | pasteText = raw })

        ClipboardFailed reason ->
            ( { model
                | pasteError =
                    Just
                        (if reason == "unsupported" then
                            T.clipboardUnavailable model.language

                         else
                            T.clipboardDenied model.language
                        )
              }
            , Cmd.none
            , Stay
            )

        DownloadIo ->
            ( model
            , Ports.downloadStudioIo
                { filename = "sails-" ++ model.base.id ++ ".io"
                , ldrText = Writer.writeDocument (Core.getDocument model.studio)
                }
            , Stay
            )

        CloseModal ->
            case topModal model of
                Just HelpModal ->
                    ( { model | helpOpen = False }, Cmd.none, Stay )

                Just ShareModal ->
                    ( setTab BuildBricksTab model, Cmd.none, Stay )

                Nothing ->
                    ( model, Cmd.none, Stay )

        OpenQrScanner ->
            ( { model | notice = Nothing }, GamePorts.openQrScanner (), Stay )

        ScannedCode raw ->
            stay (openScanned raw model)

        ScannerFailed _ ->
            ( { model | notice = Just (T.qrCameraFailed model.language) }, Cmd.none, Stay )

        CatalogFilterChanged query ->
            ( { model | catalogFilter = query }, Cmd.none, Stay )

        PaletteLeft ->
            ( model, Cmd.none, Stay )

        CanvasTapped ->
            ( model, Cmd.none, Stay )

        DockPartFetched name result ->
            stay (requestDockParts { model | dockParts = Resolve.updateCache name result Parser.parseFile model.dockParts })


{-| Open a pasted build link or LDraw text (from the hulls drawer's text field
or the clipboard), or say why it cannot be read.
-}
importPasted : String -> Model -> ( Model, Cmd Msg )
importPasted raw model =
    case Ingest.decodeShipInput Nothing raw of
        Ok decoded ->
            openDecoded decoded model

        Err err ->
            ( { model | pasteError = Just err }, Cmd.none )


{-| The modal dialog open now, if any (the topmost one, should there ever be
more than one).
-}
topModal : Model -> Maybe Modal
topModal model =
    if model.helpOpen then
        Just HelpModal

    else if model.activeTab == ShareTab then
        Just ShareModal

    else
        Nothing


{-| The key presses a modal dialog answers: Escape closes it.
-}
modalKeyDecoder : Decode.Decoder Msg
modalKeyDecoder =
    Modal.modalKeyDecoder CloseModal


{-| Replace the build with a decoded one (pasted or scanned), on the starter
hull it stands on (else the current hull). The build on the dock is saved
first, so it stays in the history.
-}
openDecoded : Ingest.DecodedShip -> Model -> ( Model, Cmd Msg )
openDecoded decoded model =
    let
        proceed () =
            let
                newBase =
                    case model.mode of
                        PlotMode plot ->
                            Editor.plotBaseFor plot.footprintStuds

                        ShipMode _ ->
                            Editor.baseOf decoded.document |> Maybe.withDefault model.base

                ( saved, saveCmd ) =
                    saveSnapshot model

                ( loaded, loadCmd ) =
                    loadBuild newBase decoded.document { saved | pasteText = "", pasteError = Nothing }
            in
            ( loaded, Cmd.batch [ saveCmd, loadCmd ] )
    in
    case model.mode of
        PlotMode plot ->
            if not model.freeBuilding && (Editor.brickCount decoded.document - plot.existingBricks > plot.budgetCoins) then
                ( { model | pasteError = Just (budgetExceededText model.language plot) }, Cmd.none )

            else
                proceed ()

        ShipMode _ ->
            proceed ()


{-| Open a scanned QR code (`Sails.QrShare.parseScanned`): a ship build link
opens as the build, like a pasted one; anything else, or a build that is not
a boat (`Sails.Ingest.validateShip`), leaves the build as it was and says why.
-}
openScanned : String -> Model -> ( Model, Cmd Msg )
openScanned raw model =
    let
        lang =
            model.language

        refuse text =
            ( { model | notice = Just text }, Cmd.none )
    in
    case QrShare.parseScanned raw of
        Err rejection ->
            refuse (scanRejectionText lang rejection)

        Ok hash ->
            case
                Ingest.decodeShipInput Nothing hash
                    |> Result.andThen (\decoded -> Ingest.validateShip decoded.document |> Result.map (\_ -> decoded))
            of
                Ok decoded ->
                    openDecoded decoded model
                        |> Tuple.mapFirst (\m -> { m | notice = Just (T.qrScanOpened lang) })

                Err _ ->
                    refuse (T.qrScanNotAShip lang)


scanRejectionText : Language -> QrShare.ScanRejection -> String
scanRejectionText lang rejection =
    case rejection of
        QrShare.RacerLink ->
            T.qrScanRacerLink lang

        QrShare.PlayLink ->
            T.qrScanPlayLink lang

        QrShare.RoomLink ->
            T.qrScanRoomLink lang

        QrShare.NotABuildLink ->
            T.qrScanNotABuild lang


{-| The page link of the build on the dock and its QR code.
-}
shareQrOf : Model -> ( String, SharedQr.QrCode )
shareQrOf model =
    let
        link =
            QrShare.shareUrl model.shareBase (Ingest.encodeShipLink (Core.getDocument model.studio))
    in
    ( link, SharedQr.qrCode link )


{-| Make the shown QR code again for the build as it is now.
-}
refreshShareQr : Model -> Model
refreshShareQr model =
    case model.shareQr of
        Just _ ->
            { model | shareQr = Just (shareQrOf model) }

        Nothing ->
            model


{-| The notice for a building that costs more coins than the plot's budget
(`Nothing` when it fits, and always in ship mode). Checked where a building is
opened from a saved build, as `openDecoded` checks a pasted one.
-}
overBudgetNotice : Model -> Document -> Maybe String
overBudgetNotice model doc =
    case model.mode of
        PlotMode plot ->
            if not model.freeBuilding && (Editor.brickCount doc - plot.existingBricks > plot.budgetCoins) then
                Just (budgetExceededText model.language plot)

            else
                Nothing

        ShipMode _ ->
            Nothing


{-| Open a drawer tab (or close it again). Opening the hulls drawer saves the
build first, so it is listed there, and later edits are saved as a new entry.
-}
openTab : BuilderTab -> Model -> ( Model, Cmd Msg )
openTab tab model =
    if (tab == BasesTab || tab == BuildingsTab) && model.activeTab /= tab then
        saveSnapshot model |> Tuple.mapFirst (toggleTab tab)

    else
        ( toggleTab tab model, Cmd.none )


{-| Replace the build with `doc` standing on `base` (a starter hull, a pasted
build or a saved one): the studio is reset (its undo history too), the view
fitted and the drawer closed. The hull is locked (`hullLocked`) when the
build still holds it as one grouped piece.
-}
loadBuild : Base -> Document -> Model -> ( Model, Cmd Msg )
loadBuild base doc model =
    let
        ( resetStudio, resetCmd, events ) =
            Core.resetDocument doc model.studio

        ( fittedStudio, fitCmd ) =
            Core.fitView resetStudio

        closed =
            setTab BuildBricksTab model

        updated =
            { closed | studio = fittedStudio, base = base }
    in
    ( updated
    , Cmd.batch
        (Cmd.map StudioMsg resetCmd
            :: Cmd.map StudioMsg fitCmd
            :: requestThumbnails updated
            :: List.map eventCmd events
        )
    )


{-| Add `file` in `colour` where `Editor.dropMatrix` puts it, close the drawer
and say what was added.
-}
addPartIn : Int -> String -> Model -> ( Model, Cmd Msg, Outcome )
addPartIn colour file model =
    let
        matrix =
            Editor.dropMatrix (Core.getDocument model.studio) model.studio.selection file

        partName =
            Editor.parts
                |> List.filter (\p -> p.file == file)
                |> List.head
                |> Maybe.map (\p -> tr model.language p.nameEn p.nameFi)
                |> Maybe.withDefault file

        noticeText =
            tr model.language ("➕ Added: " ++ partName) ("➕ Lisätty: " ++ partName)

        closed =
            setTab BuildBricksTab model
    in
    (\( m, c ) -> ( m, c, Stay ))
        (runCore
            (Core.addPartAt file colour matrix)
            { closed | activePart = file, notice = Just noticeText }
        )


{-| Run a studio step, unless the hull is locked (`hullLocked`) and the step
would split it: then the step is dropped (its model, commands and events) and
the player is told why.
-}
runCore : (Core.Model -> ( Core.Model, Cmd Core.Msg, List Core.Event )) -> Model -> ( Model, Cmd Msg )
runCore step model =
    let
        ( next, cmd, _ ) =
            runCoreEvents step model
    in
    ( next, cmd )


{-| `runCore`, also returning the events the studio raised (taps and
double-clicks on the canvas, for the movement mode).
-}
runCoreEvents : (Core.Model -> ( Core.Model, Cmd Core.Msg, List Core.Event )) -> Model -> ( Model, Cmd Msg, List Core.Event )
runCoreEvents =
    runStudio True


{-| Run a studio step; when `guarded`, drop it if it would split the locked
hull/foundation (`runCore`) or exceed the plot coin budget (`PlotMode`).
-}
runStudio : Bool -> (Core.Model -> ( Core.Model, Cmd Core.Msg, List Core.Event )) -> Model -> ( Model, Cmd Msg, List Core.Event )
runStudio guarded step model =
    let
        ( studio, cmd, events ) =
            step model.studio

        hullOK =
            not guarded
                || not (hullLocked model)
                || Editor.baseIntact model.base (Core.getDocument studio)

        foundationMoved =
            guarded
                && isPlotMode model
                && (let
                        foundationMatrices doc =
                            Document.mainPlacements doc
                                |> List.filter Editor.isFoundation
                                |> List.map .matrix
                    in
                    foundationMatrices (Core.getDocument model.studio) /= foundationMatrices (Core.getDocument studio)
                   )

        budgetError =
            if not guarded then
                Nothing

            else
                case model.mode of
                    ShipMode _ ->
                        Nothing

                    PlotMode plot ->
                        let
                            beforeCost =
                                Editor.brickCount (Core.getDocument model.studio) - plot.existingBricks

                            afterCost =
                                Editor.brickCount (Core.getDocument studio) - plot.existingBricks
                        in
                        if not model.freeBuilding && afterCost > plot.budgetCoins && afterCost > beforeCost then
                            Just (budgetExceededText model.language plot)

                        else
                            Nothing
    in
    if not hullOK || foundationMoved then
        ( { model | notice = Just (lockedBaseNotice model) }, Cmd.none, [] )

    else
        case budgetError of
            Just err ->
                ( { model | notice = Just err }, Cmd.none, [] )

            Nothing ->
                let
                    newFlattens =
                        List.length (List.filter isFlattenRequested events)
                in
                ( { model
                    | studio = studio
                    , awaitingFlatten = model.awaitingFlatten || newFlattens > 0
                    , newFlattenCount = model.newFlattenCount + newFlattens
                  }
                , Cmd.batch (Cmd.map StudioMsg cmd :: List.map eventCmd events)
                , events
                )


isFlattenRequested : Core.Event -> Bool
isFlattenRequested event =
    case event of
        Core.FlattenRequested _ ->
            True

        _ ->
            False


{-| Whether a studio event is a double-click on the canvas.
-}
isDoubleClick : Core.Event -> Bool
isDoubleClick event =
    case event of
        Core.DoubleClickedAt _ _ ->
            True

        _ ->
            False


{-| Whether a studio event is a one-finger tap on the canvas.
-}
isTap : Core.Event -> Bool
isTap event =
    case event of
        Core.TappedAt _ _ ->
            True

        _ ->
            False


eventCmd : Core.Event -> Cmd Msg
eventCmd event =
    case event of
        Core.FlattenRequested payload ->
            GamePorts.requestGeometryFlatten payload

        _ ->
            Cmd.none


{-| Select the main-model placements that hold the flattened placements `ids`.
-}
selectPlacements : List Int -> Model -> ( Model, Cmd Msg )
selectPlacements ids model =
    let
        doc =
            Core.getDocument model.studio

        holds p =
            List.member p.id ids
                || List.any (\inner -> List.member inner.id ids) (Document.constituentPlacements p.id doc)

        selection =
            Document.mainPlacements doc
                |> List.filter holds
                |> List.map .id
                |> Set.fromList
    in
    runCore (Core.update (Core.Select selection)) model


{-| Whether the selection holds a part the movement mode may move: one that is
not glued and not the locked starter hull.
-}
canMove : Model -> Bool
canMove model =
    MoveMode.canMove (isLockedBase model) model.studio


{-| Close the movement mode: back to the normal toolbar, the `Stud` step, and
body drags out of fine mode.
-}
closeMoveMode : Model -> Model
closeMoveMode model =
    { model | moveMode = Nothing, stepSize = Stud, lastTap = Nothing, studio = Core.setFineMove False model.studio }


{-| Open the movement mode on the selection, when the selection has a part it
may move (a double-tap or double-click on a brick, or the Move action).
-}
openMoveMode : Model -> Model
openMoveMode model =
    { model | moveMode = MoveMode.openSelection (isLockedBase model) model.studio }


{-| After an update, close the movement mode when the selection is no longer
the one it opened on, or when another drawer opened (`before` is the model
before the update).
-}
keepMoveMode : Model -> Model -> Model
keepMoveMode before after =
    case after.moveMode of
        Just _ ->
            if MoveMode.keepOpen after.moveMode after.studio (after.activeTab /= before.activeTab && after.activeTab /= BuildBricksTab) then
                after

            else
                closeMoveMode after

        Nothing ->
            after


{-| Remember the latest non-empty selection so gamepad `Y` (reselect) and
unselected `LS` brick cycling keep working after pressing `B` to deselect.
-}
rememberSelection : Model -> Model
rememberSelection model =
    if Set.isEmpty model.studio.selection then
        model

    else
        { model | lastSelectedIds = model.studio.selection }


isFinishDisabled : Model -> Bool
isFinishDisabled model =
    case model.mode of
        PlotMode plot ->
            not (List.isEmpty (plotChecks plot (Core.getDocument model.studio)))

        ShipMode _ ->
            False


finishActionLabel : Model -> String
finishActionLabel model =
    case model.mode of
        PlotMode _ ->
            tr model.language "Finish building" "Valmis"

        ShipMode _ ->
            tr model.language "To the shipyard" "Telakalle"


{-| Whether the starter hull is locked: the build still holds it as one
grouped piece (the main model references the hull submodel). Every starter
hull comes grouped (`Sails.Editor.bases`), so a hull is locked from the start
and needs no lock of its own: the grouping lock (`groupLockButton`) is its
lock. Pressing it on the selected hull releases the hull into its bricks
(`releasesHull`); every other edit that would split the hull is dropped
(`runCore`). A hull released into loose bricks is no longer a hull to lock:
its bricks are edited like any other.
-}
hullLocked : Model -> Bool
hullLocked model =
    Document.mainPlacements (Core.getDocument model.studio)
        |> List.any (Editor.isBasePlacement model.base)


{-| Whether a studio message is the player pressing the grouping lock on the
selected hull, LOCKED on that one group: the one edit allowed to release the
hull into its bricks.
-}
releasesHull : Core.Msg -> Model -> Bool
releasesHull msg model =
    case model.mode of
        PlotMode _ ->
            False

        ShipMode _ ->
            case msg of
                Core.ToggleGroupLock ->
                    Core.groupLock model.studio
                        == Core.GroupLockLocked
                        && baseSelected model

                _ ->
                    False


{-| Whether `placement` is the locked starter hull (the reference to the
grouped hull submodel, which exists only while the hull is locked).
-}
isLockedBase : Model -> Document.Placement -> Bool
isLockedBase model placement =
    Editor.isBasePlacement model.base placement


baseSelected : Model -> Bool
baseSelected model =
    Core.getPlacements model.studio
        |> List.any (\p -> Set.member p.id model.studio.selection && Editor.isBasePlacement model.base p)


requestThumbnails : Model -> Cmd Msg
requestThumbnails model =
    let
        missing =
            Editor.parts
                |> List.filter (\p -> not (Dict.member (PartCard.thumbnailKey p.file model.colour) model.thumbnails))
    in
    if List.isEmpty missing then
        Cmd.none

    else
        Ports.requestThumbnails
            (List.map
                (\p ->
                    { file = p.file
                    , color = model.colour
                    , rgb = Colors.resolveColor model.colour 16 |> (\c -> [ c.r, c.g, c.b ])
                    }
                )
                missing
            )


{-| The studio's own subscriptions, the geometry worker, the part pictures,
the clipboard and, while a modal dialog is open, its Escape key.
-}
subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ GamePorts.geometryFlattened (StudioMsg << Core.geometryFlattened)
        , GamePorts.geometryFlattenFailed (StudioMsg << Core.geometryFlattenFailed)
        , subscriptionsEmbedded model
        ]


{-| Subscriptions for a split-screen embedded builder where `Main` routes
shared geometry worker replies unambiguously to each player's builder.
-}
subscriptionsEmbedded : Model -> Sub Msg
subscriptionsEmbedded model =
    Sub.batch
        [ Sub.map StudioMsg (Core.subscriptions model.studio)
        , Ports.thumbnailLoaded ThumbnailLoaded
        , Ports.modelThumbnailLoaded ModelPreviewLoaded
        , Browser.Events.onVisibilityChange PageVisibility
        , Time.every 30000 ClockTick
        , Ports.clipboardRead ClipboardPasted
        , Ports.clipboardReadFailed ClipboardFailed
        , case topModal model of
            Just _ ->
                Browser.Events.onKeyDown modalKeyDecoder

            Nothing ->
                Sub.none
        ]



-- ── View ─────────────────────────────────────────────────────────────────────


{-| Height of the dock at the bottom: the modelling toolbar and the palette
row (without the full catalog).
-}
dockHeight : Int
dockHeight =
    144


{-| Compact height of the full catalog drawer.
-}
catalogDrawerHeight : Int
catalogDrawerHeight =
    240


{-| Height of a drawer. On desktop-width screens it grows to nearly the full
window, leaving a strip of the 3D view above it; phones keep the compact height.
-}
drawerHeight : Model -> Int -> Int
drawerHeight model compact =
    if model.width >= 768 then
        max compact (model.height - 120)

    else
        max compact (min (2 * compact) (model.height - 200))


{-| Height of the bottom panel depending on the active tab.
-}
tabDrawerHeight : Model -> BuilderTab -> Int
tabDrawerHeight model tab =
    case tab of
        BuildBricksTab ->
            dockHeight

        AllBricksTab ->
            dockHeight + drawerHeight model catalogDrawerHeight

        ShareTab ->
            -- A modal over the whole editor: the view keeps its size behind it.
            dockHeight

        _ ->
            drawerHeight model 280


canvasHeight : Model -> Int
canvasHeight model =
    max 160 (model.height - tabDrawerHeight model model.activeTab)


{-| The editor screen: the studio canvas, a top bar (matching Brick Racer) and
the bottom panel.
-}
view : Model -> Html Msg
view model =
    div
        [ Attr.class "brick-editor"
        , Attr.attribute "data-testid" "builder-page"
        , Attr.style "position" "absolute"
        , Attr.style "inset" "0"
        , Attr.style "overflow" "hidden"
        , Attr.style "background"
            (case model.mode of
                PlotMode _ ->
                    "radial-gradient(ellipse 85% 65% at 50% 18%, #fef3c7 0%, #bae6fd 42%, #86efac 78%, #3f6212 100%)"

                ShipMode _ ->
                    "radial-gradient(ellipse 85% 65% at 50% 18%, #1f2e3d 0%, #0d1722 55%, #050b10 100%)"
            )
        , Attr.style "color" "#f8fafc"
        , Attr.style "font-family" "var(--font-sans, system-ui, sans-serif)"
        , Attr.style "user-select" "none"
        , Attr.style "-webkit-user-select" "none"
        ]
        [ div
            [ Attr.attribute "data-testid" "builder-canvas"
            , Attr.style "position" "absolute"
            , Attr.style "top" "0"
            , Attr.style "left" "0"
            , Attr.style "width" (px model.width)
            , Attr.style "height" (px (canvasHeight model))
            , Attr.style "touch-action" "none"
            , Html.Events.on "pointerdown" (Decode.succeed CanvasTapped)
            ]
            [ Html.map StudioMsg
                (Core.viewWithExtra
                    { width = model.width
                    , height = canvasHeight model
                    , extraEntities =
                        \camera aspect ->
                            case model.mode of
                                ShipMode _ ->
                                    -- The hull spans render y 0 (deck) to -24 (keel).
                                    -- The dock water (dock y 12) lands at -4 - 12 = -16,
                                    -- 8 units above the keel; the plate deck (dock y 3)
                                    -- at -7.
                                    DockFloor.entities
                                        { baselineY = negate 4.0
                                        , dock = model.dockScene
                                        , style = model.studio.viewport.renderStyle
                                        , width = model.width
                                        , height = canvasHeight model
                                        }
                                        camera
                                        aspect

                                PlotMode _ ->
                                    DockFloor.plotEntities camera aspect
                    }
                    model.studio
                )
            ]
        , topBar model
        , noticeView model
        , checksView model
        , bottomPanel model
        , viewHelpModal model
        ]


{-| Top bar matching Brick Racer's top bar:

  - Left: Check button (`Finish`)
  - Center: Starter hulls (`BasesTab`), Share (`ShareTab`), Evaluation (`ReviewTab`)
  - Right: Fit view (`FitView`)

-}
topBar : Model -> Html Msg
topBar model =
    let
        lang =
            model.language

        tabBtn tab dataAttr label icon =
            let
                isActive =
                    model.activeTab == tab
            in
            button
                ([ Attr.type_ "button"
                 , onClick (SelectTab tab)
                 , Attr.attribute dataAttr ""
                 , Attr.attribute "aria-label" label
                 , Attr.attribute "aria-pressed"
                    (if isActive then
                        "true"

                     else
                        "false"
                    )
                 , Attr.title label
                 , Attr.style "display" "inline-flex"
                 , Attr.style "align-items" "center"
                 , Attr.style "justify-content" "center"
                 , Attr.style "width" "40px"
                 , Attr.style "height" "40px"
                 , Attr.style "flex-shrink" "0"
                 , Attr.style "border-radius" "12px"
                 , Attr.style "border"
                    (if isActive then
                        "2px solid " ++ Brand.legoYellow

                     else
                        "1px solid rgba(255, 255, 255, 0.18)"
                    )
                 , Attr.style "background"
                    (if isActive then
                        Brand.legoYellow

                     else
                        "rgba(15, 23, 42, 0.82)"
                    )
                 , Attr.style "color"
                    (if isActive then
                        Brand.legoBlack

                     else
                        "#e2e8f0"
                    )
                 , Attr.style "cursor" "pointer"
                 , Attr.style "pointer-events" "auto"
                 , Attr.style "touch-action" "manipulation"
                 , Attr.style "transition" "all 0.15s ease"
                 ]
                    ++ (if tab == ShareTab then
                            [ Attr.id "build-share-tab-btn" ]

                        else
                            []
                       )
                )
                [ icon |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [] ]

        finishDisabled =
            isFinishDisabled model

        finishLabel =
            finishActionLabel model

        fitLabel =
            case model.mode of
                PlotMode _ ->
                    tr lang "Show the whole build" "Näytä koko rakennelma"

                ShipMode _ ->
                    tr lang "Show the whole ship" "Näytä koko laiva"

        centerContent =
            case model.mode of
                ShipMode _ ->
                    [ tabBtn BasesTab "data-hulls-toggle" (tr lang "Starter hulls" "Aloitusrungot") FeatherIcons.anchor
                    , tabBtn ShareTab "data-share-toggle" (T.shareTab lang) FeatherIcons.share2
                    , tabBtn ReviewTab "data-review-toggle" (tr lang "Evaluation" "Arviointi") FeatherIcons.award
                    ]

                PlotMode plot ->
                    let
                        cost =
                            netCost model

                        badgeText =
                            if model.freeBuilding then
                                T.freeBuildingLabel lang

                            else
                                tr lang
                                    ("Coins: " ++ String.fromInt cost ++ " / " ++ String.fromInt plot.budgetCoins ++ " (1 brick = 1 coin)")
                                    ("Kolikot: " ++ String.fromInt cost ++ " / " ++ String.fromInt plot.budgetCoins ++ " (1 palikka = 1 kolikko)")
                    in
                    [ div
                        [ Attr.attribute "data-testid" "plot-coins-badge"
                        , Attr.style "display" "inline-flex"
                        , Attr.style "align-items" "center"
                        , Attr.style "padding" "6px 12px"
                        , Attr.style "border-radius" "12px"
                        , Attr.style "background" "rgba(15, 23, 42, 0.88)"
                        , Attr.style "border" "1px solid rgba(250, 204, 21, 0.45)"
                        , Attr.style "color" Brand.legoYellow
                        , Attr.style "font-size" "13px"
                        , Attr.style "font-weight" "700"
                        , Attr.style "white-space" "nowrap"
                        , Attr.style "pointer-events" "auto"
                        ]
                        [ text badgeText ]
                    , tabBtn BuildingsTab "data-buildings-toggle" (tr lang "Saved buildings" "Tallennetut rakennelmat") FeatherIcons.clock
                    , tabBtn ShareTab "data-share-toggle" (T.shareTab lang) FeatherIcons.share2
                    ]
    in
    div
        [ Attr.attribute "data-testid" "builder-topbar"
        , Attr.style "position" "absolute"
        , Attr.style "top" "0"
        , Attr.style "left" "0"
        , Attr.style "right" "0"
        , Attr.style "z-index" "30"
        , Attr.style "display" "flex"
        , Attr.style "flex-wrap" "wrap"
        , Attr.style "align-items" "center"
        , Attr.style "gap" "6px"
        , Attr.style "padding" "max(8px, env(safe-area-inset-top)) max(8px, env(safe-area-inset-right)) 8px max(8px, env(safe-area-inset-left))"
        , Attr.style "pointer-events" "none"
        ]
        [ button
            (buttonStyle (not finishDisabled)
                ++ [ onClick Finish
                   , Attr.disabled finishDisabled
                   , Attr.style "background"
                        (if finishDisabled then
                            "rgba(15, 23, 42, 0.6)"

                         else
                            Brand.legoYellow
                        )
                   , Attr.style "color"
                        (if finishDisabled then
                            "#64748b"

                         else
                            Brand.legoBlack
                        )
                   , Attr.style "border" "none"
                   , Attr.attribute "aria-label" finishLabel
                   , Attr.title finishLabel
                   ]
            )
            [ FeatherIcons.check |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml []
            ]
        , if model.xboxConnected then
            div [ Attr.style "flex-shrink" "0", Attr.style "display" "flex", Attr.style "align-items" "center" ]
                [ XboxHints.badgeSmall BtnLB ]

          else
            text ""
        , div
            [ Attr.attribute "data-testid" "topbar-tabs"
            , Attr.style "display" "flex"
            , Attr.style "align-items" "center"
            , Attr.style "justify-content" "center"
            , Attr.style "gap" "4px"
            , Attr.style "flex" "1"
            , Attr.style "min-width" "0"
            , Attr.style "overflow-x" "auto"
            , Attr.style "overflow-y" "hidden"
            ]
            centerContent
        , if model.xboxConnected then
            div [ Attr.style "flex-shrink" "0", Attr.style "display" "flex", Attr.style "align-items" "center" ]
                [ XboxHints.badgeSmall BtnRB ]

          else
            text ""
        , div [ Attr.style "margin-left" "auto", Attr.style "display" "flex", Attr.style "align-items" "center", Attr.style "gap" "4px" ]
            [ iconButton model
                fitLabel
                (if Core.groupLock model.studio == Core.GroupLockDisabled then
                    Just BtnR3

                 else
                    Nothing
                )
                FeatherIcons.maximize
                (Just FitView)
            , button
                (buttonStyle True
                    ++ [ onClick ToggleHelp
                       , Attr.attribute "data-testid" "build-help"
                       , Attr.attribute "aria-label" (T.helpLabel lang)
                       , Attr.title (T.helpLabel lang)
                       ]
                )
                [ XboxHints.smallHintOrIcon model.xboxConnected
                    BtnStart
                    (FeatherIcons.helpCircle |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ])
                ]
            ]
        ]


noticeView : Model -> Html Msg
noticeView model =
    case model.notice of
        Just message ->
            div
                [ Attr.attribute "data-testid" "builder-notice"
                , Attr.attribute "role" "status"
                , Attr.style "position" "absolute"
                , Attr.style "left" "50%"
                , Attr.style "transform" "translateX(-50%)"
                , Attr.style "top" "64px"
                , Attr.style "max-width" "calc(100% - 32px)"
                , Attr.style "padding" "6px 12px"
                , Attr.style "border-radius" "10px"
                , Attr.style "background" "rgba(15, 23, 42, 0.86)"
                , Attr.style "font-size" "13px"
                , Attr.style "text-align" "center"
                ]
                [ text message ]

        Nothing ->
            text ""


{-| The lock controls at the far right of the palette row: the grouping lock.
The starter hull comes as one grouped piece, so the grouping lock also locks
and releases the hull (`hullLocked`) and the hull needs no lock of its own.
-}
lockControls : Model -> Html Msg
lockControls model =
    div
        [ Attr.style "display" "flex"
        , Attr.style "align-items" "center"
        , Attr.style "gap" "6px"
        , Attr.style "flex-shrink" "0"
        ]
        [ groupLockButton model
        ]


{-| The grouping lock (see `Core.GroupLock`): greyed with nothing selected or
during a drag, LOCKED on exactly one group (pressing releases its bricks),
OPEN otherwise (pressing merges the selection into one group).
-}
groupLockButton : Model -> Html Msg
groupLockButton model =
    let
        lang =
            model.language

        state =
            Core.groupLock model.studio

        ( label, stateName, icon ) =
            case state of
                Core.GroupLockDisabled ->
                    ( T.groupDisabledLabel lang, "disabled", FeatherIcons.unlock )

                Core.GroupLockOpen ->
                    ( T.groupOpenLabel lang, "open", FeatherIcons.unlock )

                Core.GroupLockLocked ->
                    ( T.groupLockedLabel lang, "locked", FeatherIcons.lock )

        enabled =
            state /= Core.GroupLockDisabled

        locked =
            state == Core.GroupLockLocked
    in
    button
        ([ Attr.type_ "button"
         , Attr.attribute "data-testid" "group-lock"
         , Attr.attribute "data-state" stateName
         , Attr.disabled (not enabled)
         , Attr.style "display" "inline-flex"
         , Attr.style "align-items" "center"
         , Attr.style "justify-content" "center"
         , Attr.style "width" "40px"
         , Attr.style "height" "40px"
         , Attr.style "flex-shrink" "0"
         , Attr.style "border-radius" "12px"
         , Attr.style "border"
            (if not enabled then
                "1px solid rgba(255, 255, 255, 0.08)"

             else if locked then
                "1px solid rgba(255, 255, 255, 0.2)"

             else
                "1px solid #f59e0b"
            )
         , Attr.style "background"
            (if not enabled then
                "rgba(15, 23, 42, 0.4)"

             else if locked then
                "rgba(15, 23, 42, 0.82)"

             else
                "rgba(245, 158, 11, 0.25)"
            )
         , Attr.style "color"
            (if not enabled then
                "#475569"

             else if locked then
                "#cbd5e1"

             else
                "#fbbf24"
            )
         , Attr.style "opacity"
            (if enabled then
                "1"

             else
                "0.35"
            )
         , Attr.style "cursor"
            (if enabled then
                "pointer"

             else
                "default"
            )
         , Attr.style "touch-action" "manipulation"
         , Attr.style "pointer-events" "auto"
         , Attr.title label
         , Attr.attribute "aria-label" label
         ]
            ++ (if enabled then
                    [ onClick (StudioMsg Core.ToggleGroupLock) ]

                else
                    []
               )
        )
        [ let
            baseIcon =
                icon
                    |> FeatherIcons.withSize 18
                    |> FeatherIcons.toHtml []
          in
          if enabled then
            XboxHints.smallHintOrIcon model.xboxConnected BtnR3 baseIcon

          else
            baseIcon
        ]


{-| Render bottom panel according to active tab (matching Brick Racer).
-}
bottomPanel : Model -> Html Msg
bottomPanel model =
    case model.activeTab of
        BuildBricksTab ->
            dock model

        AllBricksTab ->
            dock model

        BasesTab ->
            viewBasesDrawer model

        BuildingsTab ->
            viewBuildingsDrawer model

        ShareTab ->
            div [] [ dock model, viewShareModal model ]

        ReviewTab ->
            viewReviewDrawer model


dock : Model -> Html Msg
dock model =
    let
        isCatalogOpen =
            model.activeTab == AllBricksTab || model.catalogOpen

        height =
            if isCatalogOpen then
                tabDrawerHeight model AllBricksTab

            else
                dockHeight
    in
    div
        [ Attr.attribute "data-testid" "builder-dock"
        , Attr.style "position" "absolute"
        , Attr.style "left" "0"
        , Attr.style "right" "0"
        , Attr.style "bottom" "0"
        , Attr.style "height" ("calc(" ++ px height ++ " + env(safe-area-inset-bottom, 0px))")
        , Attr.style "box-sizing" "border-box"
        , Attr.style "display" "flex"
        , Attr.style "flex-direction" "column"
        , Attr.style "gap" "6px"
        , Attr.style "padding" "6px max(8px, env(safe-area-inset-right)) max(6px, env(safe-area-inset-bottom)) max(8px, env(safe-area-inset-left))"
        , Attr.style "background" "rgba(15, 23, 42, 0.94)"
        , Attr.style "border-top" "1px solid rgba(148, 163, 184, 0.25)"
        ]
        ((if isCatalogOpen then
            [ catalogView model ]

          else
            []
         )
            ++ [ modellingControls model, paletteRow model ]
        )


{-| The toolbar above the palette: the part tools, or the movement tools while
the movement mode is open.
-}
modellingControls : Model -> Html Msg
modellingControls model =
    if model.moveMode /= Nothing then
        movementControls model

    else
        partControls model


{-| The modelling toolbar above the palette: undo and redo, then the tools
for the selected part. A tool is greyed out while it has nothing to work on.
-}
partControls : Model -> Html Msg
partControls model =
    let
        lang =
            model.language

        hasSelection =
            Core.hasSelection model.studio

        onBase =
            baseSelected model

        foundationLocked =
            onBase && isPlotMode model

        wide =
            model.width >= 640
    in
    div
        [ Attr.attribute "data-testid" "modelling-toolbar"
        , Attr.attribute "role" "toolbar"
        , Attr.attribute "aria-label" (tr lang "Part modeling tools" "Osan muokkaustyökalut")
        , Attr.style "display" "flex"
        , Attr.style "align-items" "center"
        , Attr.style "justify-content" "center"
        , Attr.style "gap" "6px"
        , Attr.style "flex-shrink" "0"
        ]
        [ toolButton model
            (tr lang "Undo" "Kumoa")
            (if hasSelection then
                Nothing

             else
                Just BtnView
            )
            FeatherIcons.cornerUpLeft
            (enabledIf (Core.canUndo model.studio) Undo)
        , toolButton model
            (tr lang "Redo" "Tee uudelleen")
            (if hasSelection then
                Nothing

             else
                Just BtnX
            )
            FeatherIcons.cornerUpRight
            (enabledIf (Core.canRedo model.studio) Redo)
        , toolButton model (tr lang "Turn left" "Käännä vasemmalle") Nothing FeatherIcons.rotateCcw (enabledIf (hasSelection && not foundationLocked) (Turn TurnLeft))
        , toolButton model (tr lang "Turn right" "Käännä oikealle") (Just BtnY) FeatherIcons.rotateCw (enabledIf (hasSelection && not foundationLocked) (Turn TurnRight))
        , toolButton model (tr lang "Raise" "Nosta") (Just BtnRT) FeatherIcons.arrowUp (enabledIf (hasSelection && not foundationLocked) Raise)
        , toolButton model (tr lang "Lower" "Laske") (Just BtnLT) FeatherIcons.arrowDown (enabledIf (hasSelection && not foundationLocked) Lower)
        , if wide then
            toolButton model
                (tr lang "Duplicate" "Monista")
                (if hasSelection && not onBase then
                    Just BtnView

                 else
                    Nothing
                )
                FeatherIcons.copy
                (enabledIf (hasSelection && not onBase) DuplicateSelected)

          else
            text ""
        , if wide then
            toolButton model (tr lang "Paste" "Liitä") Nothing FeatherIcons.clipboard (Just PasteSelected)

          else
            text ""
        , toolButton model
            (if foundationLocked then
                tr lang "The plot foundation cannot be deleted" "Tontin pohjalevyä ei voi poistaa"

             else if onBase then
                tr lang "The hull cannot be deleted" "Runkoa ei voi poistaa"

             else
                tr lang "Delete" "Poista"
            )
            (if hasSelection then
                Just BtnX

             else
                Nothing
            )
            FeatherIcons.trash2
            (enabledIf (hasSelection && not onBase) DeleteSelected)
        ]


{-| The toolbar above the palette while the movement mode is open (`Game.MoveMode.toolbar`).
-}
movementControls : Model -> Html Msg
movementControls model =
    let
        lang =
            model.language
    in
    MoveMode.toolbar
        { language = lang
        , width = model.width
        , movable = canMove model
        , canUndo = Core.canUndo model.studio
        , canRedo = Core.canRedo model.studio
        , stepSize = model.stepSize
        , toolbarLabel = tr lang "Movement tools" "Siirtotyökalut"
        , undoLabel = tr lang "Undo" "Kumoa"
        , redoLabel = tr lang "Redo" "Tee uudelleen"
        , moveLeftLabel = tr lang "Move left" "Siirrä vasemmalle"
        , moveRightLabel = tr lang "Move right" "Siirrä oikealle"
        , moveAwayLabel = tr lang "Move away" "Siirrä loitommas"
        , moveTowardLabel = tr lang "Move toward" "Siirrä lähemmäs"
        , moveUpLabel = tr lang "Move up" "Siirrä ylös"
        , moveDownLabel = tr lang "Move down" "Siirrä alas"
        , stepGroupLabel = tr lang "Move step" "Siirtoaskel"
        , bitLabel = tr lang "Bit" "Pikku"
        , doneLabel = tr lang "Done" "Valmis"
        , onUndo = Undo
        , onRedo = Redo
        , onMove = MoveSelected
        , onSetStepSize = SetStepSize
        , onClose = CloseMoveMode
        }


{-| A 44 px touch target of the modelling toolbar.
-}
toolButton : Model -> String -> Maybe Button -> FeatherIcons.Icon -> Maybe Msg -> Html Msg
toolButton model label maybeBtn icon maybeMsg =
    let
        enabled =
            maybeMsg /= Nothing

        baseIcon =
            icon |> FeatherIcons.withSize 16 |> FeatherIcons.toHtml []
    in
    button
        ([ Attr.type_ "button"
         , Attr.attribute "aria-label" label
         , Attr.title label
         , Attr.disabled (not enabled)
         , Attr.style "display" "inline-flex"
         , Attr.style "align-items" "center"
         , Attr.style "justify-content" "center"
         , Attr.style "width" "44px"
         , Attr.style "height" "44px"
         , Attr.style "flex-shrink" "0"
         , Attr.style "border-radius" "10px"
         , Attr.style "border"
            (if enabled then
                "1px solid rgba(255, 255, 255, 0.25)"

             else
                "1px solid rgba(255, 255, 255, 0.08)"
            )
         , Attr.style "background"
            (if enabled then
                "rgba(30, 41, 59, 0.85)"

             else
                "rgba(15, 23, 42, 0.4)"
            )
         , Attr.style "color"
            (if enabled then
                "#f8fafc"

             else
                "#475569"
            )
         , Attr.style "cursor"
            (if enabled then
                "pointer"

             else
                "default"
            )
         , Attr.style "opacity"
            (if enabled then
                "1"

             else
                "0.35"
            )
         , Attr.style "touch-action" "manipulation"
         , Attr.style "transition" "all 0.15s ease"
         ]
            ++ (case maybeMsg of
                    Just msg ->
                        [ onClick msg
                        ]

                    Nothing ->
                        []
               )
        )
        [ case maybeBtn of
            Just btn ->
                XboxHints.smallHintOrIcon model.xboxConnected btn baseIcon

            Nothing ->
                baseIcon
        ]


colourRow : Model -> Html Msg
colourRow model =
    div
        [ Attr.attribute "role" "listbox"
        , Attr.attribute "aria-label" (tr model.language "Colour" "Väri")
        , Attr.attribute "data-testid" "color-palette"
        , Attr.style "display" "grid"
        , Attr.style "grid-template-columns" "repeat(5, 26px)"
        , Attr.style "grid-template-rows" "repeat(2, 26px)"
        , Attr.style "gap" "4px"
        , Attr.style "flex-shrink" "0"
        ]
        (List.map (swatchView model)
            (if isPlotMode model then
                Editor.plotPalette

             else
                Editor.palette
            )
        )


swatchView : Model -> Editor.Swatch -> Html Msg
swatchView model swatch =
    let
        selected =
            swatch.code == model.colour

        name =
            tr model.language swatch.nameEn swatch.nameFi

        cssColour =
            Dict.get swatch.code ColorData.colorTable
                |> Maybe.map Colours.css
                |> Maybe.withDefault "#888"
    in
    button
        [ Attr.type_ "button"
        , onClick (PickColour swatch.code)
        , Attr.attribute "role" "option"
        , Attr.attribute "aria-selected"
            (if selected then
                "true"

             else
                "false"
            )
        , Attr.attribute "aria-label" name
        , Attr.title name
        , Attr.style "width" "26px"
        , Attr.style "height" "26px"
        , Attr.style "box-sizing" "border-box"
        , Attr.style "border-radius" "50%"
        , Attr.style "background" cssColour
        , Attr.style "cursor" "pointer"
        , Attr.style "touch-action" "manipulation"
        , Attr.style "border"
            (if selected then
                "2.5px solid " ++ Brand.legoYellow

             else
                "1.5px solid rgba(255, 255, 255, 0.4)"
            )
        , Attr.style "box-shadow"
            (if selected then
                "0 0 0 1.5px " ++ Brand.legoBlack ++ " inset"

             else
                "none"
            )
        ]
        []


{-| The palette row: the colours, then the full-catalog button and the parts
used last, followed by the base lock toggle on the right (matching Brick
Racer).
-}
paletteRow : Model -> Html Msg
paletteRow model =
    let
        shownParts =
            (if List.member model.activePart model.recentParts then
                model.recentParts

             else
                model.activePart :: model.recentParts
            )
                |> List.take paletteSize
    in
    div
        [ Attr.attribute "data-testid" "palette-row"
        , Attr.style "display" "flex"
        , Attr.style "align-items" "center"
        , Attr.style "gap" "8px"
        , Attr.style "width" "100%"
        , Attr.style "box-sizing" "border-box"
        , onMouseLeave PaletteLeft
        ]
        [ colourRow model
        , div
            [ Attr.style "width" "1px"
            , Attr.style "height" "48px"
            , Attr.style "background" "rgba(255, 255, 255, 0.18)"
            , Attr.style "flex-shrink" "0"
            ]
            []
        , div
            [ Attr.attribute "aria-label" (tr model.language "Parts" "Osat")
            , Attr.class "palette-scroll-x"
            , Attr.style "display" "flex"
            , Attr.style "align-items" "center"
            , Attr.style "flex" "1"
            , Attr.style "min-width" "0"
            , Attr.style "overflow-x" "auto"
            , Attr.style "overflow-y" "hidden"
            , Attr.style "-webkit-overflow-scrolling" "touch"
            , Attr.style "padding-bottom" "2px"
            ]
            [ div
                [ Attr.style "display" "flex"
                , Attr.style "align-items" "center"
                , Attr.style "gap" "6px"
                , Attr.style "flex-shrink" "0"
                , Attr.style "margin" "0 auto"
                ]
                (catalogButton model :: List.filterMap (partCard model) shownParts)
            ]
        , div
            [ Attr.style "width" "1px"
            , Attr.style "height" "48px"
            , Attr.style "background" "rgba(255, 255, 255, 0.18)"
            , Attr.style "flex-shrink" "0"
            ]
            []
        , lockControls model
        ]


{-| Opens the full catalog above the palette row, and closes it again.
-}
catalogButton : Model -> Html Msg
catalogButton model =
    let
        isOpen =
            model.activeTab == AllBricksTab || model.catalogOpen
    in
    button
        [ Attr.type_ "button"
        , onClick ToggleCatalog
        , Attr.attribute "data-catalog-toggle" ""
        , Attr.style "flex-shrink" "0"
        , Attr.style "width" "56px"
        , Attr.style "height" "56px"
        , Attr.style "padding" "0"
        , Attr.style "display" "flex"
        , Attr.style "align-items" "center"
        , Attr.style "justify-content" "center"
        , Attr.style "border-radius" "10px"
        , Attr.style "border" "2px dashed rgba(250, 200, 10, 0.6)"
        , Attr.style "background"
            (if isOpen then
                "rgba(250, 200, 10, 0.35)"

             else
                "rgba(250, 200, 10, 0.15)"
            )
        , Attr.style "color" Brand.legoYellow
        , Attr.style "cursor" "pointer"
        , Attr.style "touch-action" "manipulation"
        , Attr.attribute "aria-label" (tr model.language "All bricks" "Kaikki palikat")
        , Attr.attribute "aria-pressed"
            (if isOpen then
                "true"

             else
                "false"
            )
        , Attr.title (tr model.language "Browse all categorized bricks" "Selaa kaikkia osia kategorioittain")
        ]
        [ FeatherIcons.box |> FeatherIcons.withSize 22 |> FeatherIcons.toHtml [] ]


{-| A part card of the palette row; the active part (added last) is starred.
-}
partCard : Model -> String -> Maybe (Html Msg)
partCard model file =
    Editor.parts
        |> List.filter (\p -> p.file == file)
        |> List.head
        |> Maybe.map
            (\entry ->
                let
                    isActive =
                        file == model.activePart

                    name =
                        tr model.language entry.nameEn entry.nameFi

                    number =
                        String.replace ".dat" "" entry.file
                in
                PartCard.compactView
                    { imageUrl = Dict.get (PartCard.thumbnailKey entry.file model.colour) model.thumbnails
                    , tooltip =
                        name
                            ++ " ("
                            ++ number
                            ++ ")"
                            ++ (if isActive then
                                    " [" ++ tr model.language "Active" "Valittu" ++ "]"

                                else
                                    ""
                               )
                    , ariaLabel =
                        (if isActive then
                            "[★] "

                         else
                            ""
                        )
                            ++ tr model.language "Add " "Lisää "
                            ++ name
                    , badge =
                        if isActive then
                            Just { text = "★", muted = False }

                        else
                            Nothing
                    , onClick = Just (AddPart entry.file)
                    , attributes =
                        if isActive then
                            [ Attr.style "border" ("2px solid " ++ Brand.legoYellow)
                            , Attr.style "box-shadow" "0 0 8px rgba(250, 200, 10, 0.4)"
                            ]

                        else
                            []
                    }
            )


{-| The full catalog: every part of the editor in its group, with a filter
field that keeps to the top. Groups with no matching part are hidden.
-}
catalogView : Model -> Html Msg
catalogView model =
    let
        lang =
            model.language

        matching category =
            List.filter (matchesFilter model.catalogFilter) category.parts

        section offset category =
            let
                parts =
                    matching category
            in
            div [ Attr.style "display" "flex", Attr.style "flex-direction" "column", Attr.style "gap" "8px" ]
                [ div
                    [ Attr.style "font-size" "12px"
                    , Attr.style "font-weight" "800"
                    , Attr.style "color" Brand.legoYellow
                    , Attr.style "text-transform" "uppercase"
                    , Attr.style "letter-spacing" "0.5px"
                    ]
                    [ text (tr lang category.titleEn category.titleFi) ]
                , div
                    [ Attr.style "display" "grid"
                    , Attr.style "grid-template-columns" "repeat(auto-fill, minmax(110px, 1fr))"
                    , Attr.style "gap" "8px"
                    ]
                    (List.indexedMap (\i entry -> catalogCard model (offset + i) entry) parts)
                ]

        renderedSections =
            (case model.mode of
                PlotMode _ ->
                    Editor.plotPartCategories

                ShipMode _ ->
                    Editor.partCategories
            )
                |> List.filter (\category -> not (List.isEmpty (matching category)))
                |> List.foldl
                    (\cat ( offset, acc ) ->
                        let
                            count =
                                List.length (matching cat)
                        in
                        ( offset + count, acc ++ [ section offset cat ] )
                    )
                    ( 0, [] )
                |> Tuple.second
    in
    div
        [ Attr.attribute "data-catalog" ""
        , Attr.style "flex-shrink" "0"
        , Attr.style "height" (px (drawerHeight model catalogDrawerHeight))
        , Attr.style "box-sizing" "border-box"
        , Attr.style "overflow-y" "auto"
        , Attr.style "padding" "10px 12px"
        , Attr.style "border-radius" "12px"
        , Attr.style "border" "1px solid rgba(255, 255, 255, 0.12)"
        , Attr.style "background" "rgba(5, 19, 29, 0.96)"
        ]
        [ div [ Attr.style "display" "flex", Attr.style "flex-direction" "column", Attr.style "gap" "12px" ]
            [ div
                [ Attr.style "position" "sticky"
                , Attr.style "top" "0"
                , Attr.style "z-index" "1"
                , Attr.style "display" "flex"
                , Attr.style "justify-content" "center"
                , Attr.style "padding-bottom" "2px"
                , Attr.style "background" "rgba(5, 19, 29, 0.96)"
                ]
                [ input
                    [ Attr.type_ "search"
                    , Attr.value model.catalogFilter
                    , onInput CatalogFilterChanged
                    , Attr.placeholder (tr lang "Filter by name or number" "Suodata nimellä tai numerolla")
                    , Attr.attribute "aria-label" (tr lang "Filter bricks" "Suodata palikoita")
                    , Attr.attribute "autocomplete" "off"
                    , Attr.attribute "autocapitalize" "none"
                    , Attr.attribute "spellcheck" "false"
                    , Attr.style "width" "100%"
                    , Attr.style "max-width" "280px"
                    , Attr.style "box-sizing" "border-box"
                    , Attr.style "padding" "8px 12px"
                    , Attr.style "border-radius" "10px"
                    , Attr.style "border" "1px solid rgba(255, 255, 255, 0.25)"
                    , Attr.style "background" "rgba(15, 23, 42, 0.85)"
                    , Attr.style "color" "#f8fafc"
                    , Attr.style "font-size" "14px"
                    ]
                    []
                ]
            , div [ Attr.style "display" "flex", Attr.style "flex-direction" "column", Attr.style "gap" "16px" ]
                renderedSections
            ]
        ]


{-| A part of the full catalog: its picture on the palette cards' light tile,
its name and its number.
-}
catalogCard : Model -> Int -> PartEntry -> Html Msg
catalogCard model idx entry =
    let
        name =
            tr model.language entry.nameEn entry.nameFi

        number =
            String.replace ".dat" "" entry.file

        isCursor =
            model.xboxConnected && model.drawerCursor == idx
    in
    button
        ([ Attr.type_ "button"
         , onClick (AddPart entry.file)
         , Attr.attribute "aria-label" (tr model.language "Add " "Lisää " ++ name)
         , Attr.title (name ++ " (" ++ number ++ ")")
         , Attr.style "display" "flex"
         , Attr.style "flex-direction" "column"
         , Attr.style "align-items" "center"
         , Attr.style "justify-content" "center"
         , Attr.style "gap" "4px"
         , Attr.style "padding" "8px 6px"
         , Attr.style "border-radius" "10px"
         , Attr.style "background" "rgba(15, 23, 42, 0.75)"
         , Attr.style "border" "1px solid rgba(255, 255, 255, 0.12)"
         , Attr.style "color" "#f8fafc"
         , Attr.style "cursor" "pointer"
         , Attr.style "touch-action" "manipulation"
         , Attr.style "transition" "all 0.15s ease"
         ]
            ++ cursorOutlineAttrs isCursor
        )
        [ div
            [ Attr.style "width" "64px"
            , Attr.style "height" "64px"
            , Attr.style "box-sizing" "border-box"
            , Attr.style "padding" "4px"
            , Attr.style "display" "flex"
            , Attr.style "align-items" "center"
            , Attr.style "justify-content" "center"
            , Attr.style "border-radius" "8px"
            , Attr.style "background"
                "radial-gradient(circle at 50% 45%, var(--color-bg-subtle) 0%, color-mix(in srgb, var(--color-border-default) 80%, var(--color-text-subtle)) 75%)"
            , Attr.style "box-shadow" "inset 0 0 0 1px rgba(255, 255, 255, 0.35)"
            ]
            [ case Dict.get (PartCard.thumbnailKey entry.file model.colour) model.thumbnails of
                Just url ->
                    Html.img
                        [ Attr.src url
                        , Attr.alt name
                        , Attr.style "max-width" "100%"
                        , Attr.style "max-height" "100%"
                        , Attr.style "object-fit" "contain"
                        ]
                        []

                Nothing ->
                    span [ Attr.style "font-size" "20px" ] [ text "🧊" ]
            ]
        , div [ Attr.style "font-size" "11px", Attr.style "font-weight" "700", Attr.style "text-align" "center", Attr.style "line-height" "1.2" ]
            [ text name ]
        , div [ Attr.style "font-size" "9px", Attr.style "color" "#94a3b8" ]
            [ text ("#" ++ number) ]
        ]


{-| Drawer of the starter hulls (matching Brick Racer's `viewBasesDrawer`): at
the top a field for a pasted build link or LDraw text, the paste-from-clipboard
button and the QR scan button; then the saved builds (`historyCards`), and
under the "Ready-made hulls" subtitle the starter hulls, each with its picture.
-}
viewBasesDrawer : Model -> Html Msg
viewBasesDrawer model =
    let
        lang =
            model.language

        savedCount =
            List.length (List.filter (savedHere model) (BuildHistory.entries model.history))

        renderBaseCard idx base =
            let
                isCurrent =
                    base.id == model.base.id

                isCursor =
                    model.xboxConnected && model.drawerCursor == savedCount + idx

                name =
                    baseName lang base
            in
            button
                ([ Attr.type_ "button"
                 , onClick (SelectHull base)
                 , Attr.attribute "data-hull" base.id
                 , Attr.attribute "aria-pressed"
                    (if isCurrent then
                        "true"

                     else
                        "false"
                    )
                 , Attr.style "display" "flex"
                 , Attr.style "flex-direction" "column"
                 , Attr.style "gap" "8px"
                 , Attr.style "padding" "10px 12px"
                 , Attr.style "border-radius" "12px"
                 , Attr.style "border"
                    (if isCurrent then
                        "2px solid " ++ Brand.legoYellow

                     else
                        "1px solid rgba(255, 255, 255, 0.15)"
                    )
                 , Attr.style "background"
                    (if isCurrent then
                        "rgba(250, 200, 10, 0.16)"

                     else
                        "rgba(15, 23, 42, 0.7)"
                    )
                 , Attr.style "color" Brand.legoWhite
                 , Attr.style "cursor" "pointer"
                 , Attr.style "text-align" "left"
                 , Attr.style "touch-action" "manipulation"
                 ]
                    ++ cursorOutlineAttrs isCursor
                )
                [ cardPicture name
                    (Dict.get (hullPreviewKey base) model.previews)
                    (Just ("base-previews/" ++ base.id ++ ".png"))
                , div []
                    [ div [ Attr.style "font-weight" "800", Attr.style "font-size" "13px" ] [ text ("⚓ " ++ name) ]
                    , div [ Attr.style "font-size" "11px", Attr.style "color" "#94a3b8", Attr.style "margin-top" "2px" ]
                        [ text (String.fromInt base.partCount ++ tr lang " parts • bow, deck and hull" " osaa • keula, kansi ja runko") ]
                    ]
                ]
    in
    div (drawerStyle (drawerHeight model 280) ++ [ Attr.attribute "data-hulls" "", Attr.attribute "data-testid" "bases-drawer" ])
        [ div [ Attr.style "display" "flex", Attr.style "flex-direction" "column", Attr.style "gap" "10px", Attr.style "height" "100%", Attr.style "overflow-y" "auto" ]
            [ div [ Attr.attribute "data-testid" "hulls-actions", Attr.style "display" "flex", Attr.style "align-items" "center", Attr.style "gap" "8px" ]
                [ pasteField model
                , pasteClipboardButton lang
                , scanQrButton lang
                ]
            , case model.pasteError of
                Just err ->
                    div [ Attr.attribute "data-testid" "paste-error", Attr.attribute "role" "alert", Attr.style "color" "#ef4444", Attr.style "font-size" "12px" ] [ text err ]

                Nothing ->
                    text ""
            , div [ Attr.attribute "data-hulls-section" "", Attr.attribute "data-testid" "own-builds", Attr.style "display" "flex", Attr.style "flex-direction" "column", Attr.style "gap" "10px" ]
                [ drawerHeading (T.buildHistoryHeading lang)
                , historyCards model
                ]
            , div [ Attr.attribute "data-hulls-section" "", Attr.attribute "data-testid" "ready-made-hulls-heading" ]
                [ drawerHeading (T.readyMadeHulls lang) ]
            , div (Attr.attribute "data-hulls-section" "" :: Attr.attribute "data-testid" "base-hulls" :: cardGridStyle)
                (List.indexedMap renderBaseCard Editor.bases)
            ]
        ]


{-| The hulls drawer's field for a pasted build link or LDraw text (a small
text area, as LDraw text has many lines) and its Open button.
-}
pasteField : Model -> Html Msg
pasteField model =
    let
        lang =
            model.language
    in
    div [ Attr.style "display" "flex", Attr.style "gap" "6px", Attr.style "flex" "1", Attr.style "min-width" "0" ]
        [ textarea
            [ Attr.attribute "data-testid" "paste-input"
            , Attr.placeholder (T.pastePlaceholder lang)
            , Attr.attribute "aria-label" (T.pastePlaceholder lang)
            , Attr.attribute "autocapitalize" "none"
            , Attr.attribute "spellcheck" "false"
            , Attr.value model.pasteText
            , onInput PasteTextChanged
            , Attr.rows 1
            , Attr.style "flex" "1"
            , Attr.style "min-width" "0"
            , Attr.style "height" "40px"
            , Attr.style "box-sizing" "border-box"
            , Attr.style "padding" "10px 8px"
            , Attr.style "border-radius" "8px"
            , Attr.style "background" "rgba(15, 23, 42, 0.8)"
            , Attr.style "border" "1px solid rgba(148, 163, 184, 0.3)"
            , Attr.style "color" Brand.legoWhite
            , Attr.style "font-family" "monospace"
            , Attr.style "font-size" "12px"
            , Attr.style "resize" "none"
            , Attr.style "user-select" "text"
            , Attr.style "-webkit-user-select" "text"
            ]
            []
        , button
            [ Attr.type_ "button"
            , onClick SubmitPaste
            , Attr.attribute "data-testid" "paste-open"
            , Attr.style "padding" "0 14px"
            , Attr.style "height" "40px"
            , Attr.style "flex-shrink" "0"
            , Attr.style "border-radius" "8px"
            , Attr.style "background" Brand.legoYellow
            , Attr.style "color" Brand.legoBlack
            , Attr.style "font-weight" "800"
            , Attr.style "font-size" "13px"
            , Attr.style "cursor" "pointer"
            , Attr.style "border" "none"
            , Attr.style "touch-action" "manipulation"
            ]
            [ text (T.openPasted lang) ]
        ]


drawerHeading : String -> Html msg
drawerHeading label =
    h3 [ Attr.style "font-size" "13px", Attr.style "font-weight" "800", Attr.style "color" Brand.legoYellow, Attr.style "text-transform" "uppercase", Attr.style "margin" "0" ]
        [ text label ]


{-| The card grid of the hulls drawer: as many columns as fit, so a phone in
landscape shows a row of small cards rather than two huge ones.
-}
cardGridStyle : List (Html.Attribute msg)
cardGridStyle =
    [ Attr.style "display" "grid"
    , Attr.style "grid-template-columns" "repeat(auto-fill, minmax(132px, 1fr))"
    , Attr.style "gap" "10px"
    ]


{-| The square picture of a hull or saved build card: the rendered picture
when it has arrived, else the bundled one (`fallback`, drawn as a background
so a missing file shows the empty frame rather than a broken image), else an
anchor.
-}
cardPicture : String -> Maybe String -> Maybe String -> Html msg
cardPicture name rendered fallback =
    div
        [ Attr.attribute "data-testid" "card-picture"
        , Attr.style "width" "100%"
        , Attr.style "aspect-ratio" "1 / 1"
        , Attr.style "border-radius" "8px"
        , Attr.style "overflow" "hidden"
        , Attr.style "background-color" "#070c14"
        , Attr.style "border" "1px solid rgba(255, 255, 255, 0.08)"
        , Attr.style "display" "flex"
        , Attr.style "align-items" "center"
        , Attr.style "justify-content" "center"
        ]
        [ case ( rendered, fallback ) of
            ( Just url, _ ) ->
                Html.img
                    [ Attr.src url
                    , Attr.alt name
                    , Attr.attribute "data-preview" "rendered"
                    , Attr.style "width" "100%"
                    , Attr.style "height" "100%"
                    , Attr.style "object-fit" "contain"
                    ]
                    []

            ( Nothing, Just url ) ->
                div
                    [ Attr.attribute "role" "img"
                    , Attr.attribute "aria-label" name
                    , Attr.attribute "data-preview" "bundled"
                    , Attr.style "width" "100%"
                    , Attr.style "height" "100%"
                    , Attr.style "background-image" ("url(\"" ++ url ++ "\")")
                    , Attr.style "background-size" "contain"
                    , Attr.style "background-position" "center"
                    , Attr.style "background-repeat" "no-repeat"
                    ]
                    []

            ( Nothing, Nothing ) ->
                span [ Attr.style "font-size" "28px", Attr.style "opacity" "0.6" ] [ text "⚓" ]
        ]


{-| The building editor's drawer of saved buildings: the buildings saved on this
plot's foundation (`savedHere`), as cards like the ship's saved builds. A tap
opens one again.
-}
viewBuildingsDrawer : Model -> Html Msg
viewBuildingsDrawer model =
    div (drawerStyle (drawerHeight model 280) ++ [ Attr.attribute "data-testid" "buildings-drawer" ])
        [ div [ Attr.style "display" "flex", Attr.style "flex-direction" "column", Attr.style "gap" "10px", Attr.style "height" "100%", Attr.style "overflow-y" "auto" ]
            [ drawerHeading (T.buildHistoryHeading model.language)
            , historyCards model
            ]
        ]


{-| Whether a saved build is listed in this editor: the ship editor lists every
saved ship, the building editor only the buildings on its own foundation.
-}
savedHere : Model -> BuildHistory.Entry -> Bool
savedHere model entry =
    isShipMode model || entry.base == model.base.id


{-| The saved builds (`Game.BuildHistory`), newest first, as cards like the
hull cards: a picture of the build, its hull, part count and age. A tap opens
the build again; the build open now is marked.
-}
historyCards : Model -> Html Msg
historyCards model =
    let
        lang =
            model.language

        card idx entry =
            let
                hullName =
                    if isShipMode model then
                        Editor.bases
                            |> List.filter (\b -> b.id == entry.base)
                            |> List.head
                            |> Maybe.map (baseName lang)
                            |> Maybe.withDefault (tr lang "Ship" "Laiva")

                    else
                        tr lang "Building" "Rakennelma"

                isCurrent =
                    entry.code == model.savedCode

                isCursor =
                    model.xboxConnected && model.drawerCursor == idx
            in
            div [ Attr.style "position" "relative" ]
                [ button
                    ([ Attr.type_ "button"
                     , onClick (RestoreBuild entry)
                     , Attr.attribute "data-history-entry" (String.fromInt entry.savedAt)
                     , Attr.attribute "aria-label" (T.restoreBuildLabel lang hullName)
                     , Attr.title (T.restoreBuildLabel lang hullName)
                     , Attr.style "display" "flex"
                     , Attr.style "flex-direction" "column"
                     , Attr.style "gap" "8px"
                     , Attr.style "padding" "10px 12px"
                     , Attr.style "border-radius" "12px"
                     , Attr.style "border"
                        (if isCurrent then
                            "2px solid " ++ Brand.legoYellow

                         else
                            "1px solid rgba(255, 255, 255, 0.15)"
                        )
                     , Attr.style "background" "rgba(15, 23, 42, 0.7)"
                     , Attr.style "color" Brand.legoWhite
                     , Attr.style "cursor" "pointer"
                     , Attr.style "text-align" "left"
                     , Attr.style "touch-action" "manipulation"
                     ]
                        ++ cursorOutlineAttrs isCursor
                    )
                    [ cardPicture hullName (Dict.get entry.code model.previews) Nothing
                    , div []
                        [ div [ Attr.style "font-weight" "800", Attr.style "font-size" "13px" ] [ text ("↺ " ++ hullName) ]
                        , div [ Attr.style "font-size" "11px", Attr.style "color" "#94a3b8", Attr.style "margin-top" "2px" ]
                            [ text
                                (T.buildHistoryParts lang entry.parts
                                    ++ " • "
                                    ++ (if isCurrent then
                                            T.buildHistoryCurrent lang

                                        else
                                            T.buildHistoryAge lang (max 0 (model.clock - entry.savedAt))
                                       )
                                )
                            ]
                        ]
                    ]
                , removeBuildButton lang entry.code hullName
                ]
    in
    case List.filter (savedHere model) (BuildHistory.entries model.history) of
        [] ->
            div [ Attr.attribute "data-testid" "build-history-empty", Attr.style "font-size" "12px", Attr.style "color" "#94a3b8" ]
                [ text (T.buildHistoryEmpty lang) ]

        saved ->
            div (Attr.attribute "data-testid" "build-history" :: cardGridStyle)
                (List.indexedMap card saved)


{-| The share dialog (`ShareTab`, a modal): `Game.Modal.shareDialog`.
-}
viewShareModal : Model -> Html Msg
viewShareModal model =
    let
        lang =
            model.language

        ( link, code ) =
            case model.shareQr of
                Just shown ->
                    shown

                Nothing ->
                    shareQrOf model
    in
    div []
        [ Modal.shareDialog
            { id = "build-share-dialog"
            , title = T.shareDialogTitle lang
            , closeLabel = T.closeDialog lang
            , onClose = CloseModal
            , codeLabel = T.shareCodeLabel lang
            , copyLabel = T.copyShareLink lang
            , copyButtonLabel = T.copyButton lang
            , copiedLabel = T.shareCopied lang
            , copied = model.shareCopied
            , onCopy = CopyBuildCode
            , downloadIoLabel = T.shareDownloadIo lang
            , onDownloadIo = DownloadIo
            , link = link
            , qr = code
            , qrCaption = T.qrShareCaption lang
            , qrTooLarge = T.qrTooLarge lang
            , width = model.width
            , height = model.height
            }
        , if model.xboxConnected then
            div
                [ Attr.style "position" "absolute"
                , Attr.style "bottom" "16px"
                , Attr.style "left" "50%"
                , Attr.style "transform" "translateX(-50%)"
                , Attr.style "z-index" "60"
                , Attr.style "display" "flex"
                , Attr.style "align-items" "center"
                , Attr.style "gap" "12px"
                , Attr.style "padding" "8px 14px"
                , Attr.style "border-radius" "9999px"
                , Attr.style "background" "rgba(15, 23, 42, 0.94)"
                , Attr.style "border" "1px solid rgba(250, 200, 10, 0.45)"
                , Attr.style "color" "#f8fafc"
                , Attr.style "font-size" "12px"
                , Attr.style "font-weight" "700"
                ]
                [ span [ Attr.style "display" "inline-flex", Attr.style "align-items" "center", Attr.style "gap" "4px" ]
                    [ XboxHints.badgeSmall BtnX, text (T.copyButton lang) ]
                , span [ Attr.style "display" "inline-flex", Attr.style "align-items" "center", Attr.style "gap" "4px" ]
                    [ XboxHints.badgeSmall BtnY, text (T.shareDownloadIo lang) ]
                , span [ Attr.style "display" "inline-flex", Attr.style "align-items" "center", Attr.style "gap" "4px" ]
                    [ XboxHints.badgeSmall BtnB, text (T.closeDialog lang) ]
                ]

          else
            text ""
        ]


{-| The builder help modal, tailored to `ShipMode` (hull, mast, sail, cannons)
vs `PlotMode` (`1 coin = 1 brick`, locked 6×6 foundation, footprint/height bounds).
-}
viewHelpModal : Model -> Html Msg
viewHelpModal model =
    if model.helpOpen then
        let
            lang =
                model.language

            modeHelp =
                case model.mode of
                    ShipMode _ ->
                        T.buildShipModeHelp lang

                    PlotMode _ ->
                        T.buildPlotModeHelp lang
        in
        Modal.modalFrame
            { id = "build-help-dialog"
            , testId = "build-help-panel"
            , title = T.buildHelpTitle lang
            , closeLabel = T.closeDialog lang
            , onClose = CloseModal
            }
            [ div
                [ Attr.attribute "data-testid" "build-help-mode"
                , Attr.style "font-size" "13px"
                , Attr.style "line-height" "1.5"
                , Attr.style "color" "#e2e8f0"
                , Attr.style "margin-bottom" "10px"
                ]
                [ text modeHelp ]
            , div
                [ Attr.attribute "data-testid" "build-help-controls"
                , Attr.style "font-size" "12px"
                , Attr.style "line-height" "1.5"
                , Attr.style "color" "#cbd5e1"
                , Attr.style "padding" "10px 12px"
                , Attr.style "border-radius" "10px"
                , Attr.style "background" "rgba(15, 23, 42, 0.7)"
                , Attr.style "border" "1px solid rgba(148, 163, 184, 0.2)"
                ]
                [ text (T.buildControlsHelp lang) ]
            , div
                [ Attr.attribute "data-testid" "build-help-gamepad"
                , Attr.style "font-size" "12px"
                , Attr.style "line-height" "1.5"
                , Attr.style "color" "#cbd5e1"
                , Attr.style "padding" "10px 12px"
                , Attr.style "margin-top" "8px"
                , Attr.style "border-radius" "10px"
                , Attr.style "background" "rgba(15, 23, 42, 0.7)"
                , Attr.style "border" "1px solid rgba(250, 200, 10, 0.25)"
                ]
                [ text (T.buildGamepadHelp lang) ]
            , if model.xboxConnected then
                let
                    finishDisabled =
                        isFinishDisabled model

                    helpActionBtn btn label bg fg disabled maybeMsg =
                        button
                            ([ Attr.type_ "button"
                             , Attr.disabled disabled
                             , Attr.style "display" "inline-flex"
                             , Attr.style "align-items" "center"
                             , Attr.style "gap" "6px"
                             , Attr.style "padding" "6px 12px"
                             , Attr.style "border-radius" "10px"
                             , Attr.style "border" "1px solid rgba(255, 255, 255, 0.2)"
                             , Attr.style "background" bg
                             , Attr.style "color" fg
                             , Attr.style "font-size" "12px"
                             , Attr.style "font-weight" "700"
                             , Attr.style "cursor"
                                (if disabled then
                                    "default"

                                 else
                                    "pointer"
                                )
                             ]
                                ++ (case maybeMsg of
                                        Just msg ->
                                            [ onClick msg ]

                                        Nothing ->
                                            []
                                   )
                            )
                            [ XboxHints.badgeSmall btn, text label ]
                in
                div
                    [ Attr.attribute "data-testid" "build-help-actions"
                    , Attr.style "display" "flex"
                    , Attr.style "flex-wrap" "wrap"
                    , Attr.style "align-items" "center"
                    , Attr.style "justify-content" "flex-end"
                    , Attr.style "gap" "8px"
                    , Attr.style "margin-top" "12px"
                    ]
                    [ helpActionBtn BtnB (T.closeDialog lang) "rgba(30, 41, 59, 0.85)" "#f8fafc" False (Just CloseModal)
                    , helpActionBtn BtnX (tr lang "Leave without saving" "Poistu tallentamatta") "rgba(127, 29, 29, 0.75)" "#fecaca" False (Just Leave)
                    , helpActionBtn BtnA
                        (finishActionLabel model)
                        (if finishDisabled then
                            "rgba(30, 41, 59, 0.5)"

                         else
                            Brand.legoYellow
                        )
                        (if finishDisabled then
                            "#64748b"

                         else
                            Brand.legoBlack
                        )
                        finishDisabled
                        (enabledIf (not finishDisabled) Finish)
                    ]

              else
                text ""
            ]

    else
        text ""


{-| What a ship still lacks to sail and fight: a mast, a sail, a gun. The
builder shows a prompt with a one-tap fix for each (`shipChecks`) until the
part is on board.
-}
type ShipCheck
    = NoMast
    | NoSail
    | NoGuns
    | UnsupportedSail


{-| The checks a build fails, in prompt order. Each one is there only while
the ship has no part of its kind at all:

  - `NoMast`: no mast part (what `Sails.Ingest` counts as a mast, the antenna
    `3957a`, or the editor's mast pillar `43888`) and no mast stacked from
    1 x 1 round bricks (`hasRoundBrickMast`),
  - `NoSail`: no placement passes `Sails.Ingest.sailRule`, the rule the game
    raises and lowers the sails by (flags and cloth, or white 1 x N bricks on
    the deck),
  - `NoGuns`: no cannon (`Sails.Ingest.isCannonPart`, e.g. `32828`),
  - `UnsupportedSail`: a sail stands on nothing (`Sails.Editor.standsOnSomething`:
    no hull, mast or other part under its footprint at or below its lowest
    point). It floats, and the game folds it down onto the deck
    (`Sails.ShipMesh.sailFootOf`). This one only warns: it has no helper
    button (the fix is to put the sail on something) and does not stop the
    ship from sailing.

-}
shipChecks : Document -> List ShipCheck
shipChecks doc =
    let
        placements =
            Document.flattenedPlacements doc

        isSail =
            Ingest.sailRule placements

        isMast part =
            Ingest.isMastPart part || String.contains "43888" (String.toLower part)

        hasMast =
            List.any (.part >> isMast) placements || hasRoundBrickMast placements

        worldParts =
            List.map (\p -> { part = p.part, matrix = p.matrix }) placements

        floats p =
            isSail p && not (Editor.standsOnSomething worldParts { part = p.part, matrix = p.matrix })
    in
    List.filterMap identity
        [ if hasMast then
            Nothing

          else
            Just NoMast
        , if List.any isSail placements then
            Nothing

          else
            Just NoSail
        , if List.any (.part >> Ingest.isCannonPart) placements then
            Nothing

          else
            Just NoGuns
        , if List.any floats placements then
            Just UnsupportedSail

          else
            Nothing
        ]


{-| Whether the build has a mast stacked from 1 x 1 round bricks (`3062a`,
`3062b`): two or more of them in one column (the same x and z), as the NPC
ships' mast segments and many player builds are made. A single round brick
on the deck is a bollard, not a mast.
-}
hasRoundBrickMast : List Document.Placement -> Bool
hasRoundBrickMast placements =
    let
        isRoundBrick p =
            List.member (String.replace ".dat" "" (String.toLower p.part)) [ "3062a", "3062b", "parts/3062a", "parts/3062b" ]

        column p =
            let
                origin =
                    Mat4.transform p.matrix (vec3 0 0 0)
            in
            ( round (Vec3.getX origin), round (Vec3.getZ origin) )

        columns =
            placements
                |> List.filter isRoundBrick
                |> List.map column
    in
    List.any (\c -> List.length (List.filter ((==) c) columns) >= 2) columns


{-| The helper that fixes a check: a mast (antenna `3957a`), a white
(colour 15) 1 x 3 brick sail (`3622`), or a cannon (`32828`). A floating sail
(`UnsupportedSail`) has none: the player puts the sail on something.
-}
shipCheckFix : ShipCheck -> Maybe Msg
shipCheckFix check =
    case check of
        NoMast ->
            Just (AddPartList [ "3957a.dat" ])

        NoSail ->
            Just (AddPartInColour 15 "3622.dat")

        NoGuns ->
            Just (AddPartList [ "32828.dat" ])

        UnsupportedSail ->
            Nothing


{-| A check's prompt, its detail line and its helper button label (empty
for a check without a helper, `shipCheckFix`).
-}
shipCheckText : Language -> ShipCheck -> { title : String, detail : String, button : String }
shipCheckText lang check =
    case check of
        NoMast ->
            { title = tr lang "Your ship has no mast" "Laivassasi ei ole mastoa"
            , detail = tr lang "Add a mast (antenna 3957a) on the deck to carry the sails." "Lisää masto (antenni 3957a) kannelle kantamaan purjeita."
            , button = tr lang "Add mast" "Lisää masto"
            }

        NoSail ->
            { title = tr lang "Your ship has no sails" "Laivassasi ei ole purjeita"
            , detail = tr lang "Add a white 1 x 3 brick on the deck as a sail to catch the wind." "Lisää valkoinen 1 x 3 -palikka kannelle purjeeksi ottamaan tuulta."
            , button = tr lang "Add sail" "Lisää purje"
            }

        NoGuns ->
            { title = tr lang "Your ship has no guns" "Laivassasi ei ole tykkejä"
            , detail = tr lang "Add a cannon (32828) to sink pirate ships for gold coins." "Lisää tykki (32828) upottaaksesi merirosvolaivoja kultakolikoiksi."
            , button = tr lang "Add cannon" "Lisää tykki"
            }

        UnsupportedSail ->
            { title = tr lang "A sail is not on anything" "Purje ei ole minkään päällä"
            , detail = tr lang "Put each sail on the deck or a mast so it has something to stand on." "Aseta jokainen purje kannelle tai mastoon, että sillä on tuki."
            , button = ""
            }


{-| What a plot build violates: bricks outside the plot's stud footprint, or
stacked above `maxHeightPlates`.
-}
type PlotCheck
    = OutOfFootprint
    | TooTall


{-| Check whether all non-foundation placements stay within the plot's
footprint and height limit.
-}
plotChecks : PlotConfig -> Document -> List PlotCheck
plotChecks plot doc =
    let
        bounds =
            Editor.plotBoundsCheck
                { footprintStuds = plot.footprintStuds
                , maxHeightPlates = plot.maxHeightPlates
                }
                doc
    in
    List.filterMap identity
        [ if bounds.outOfFootprint then
            Just OutOfFootprint

          else
            Nothing
        , if bounds.tooTall then
            Just TooTall

          else
            Nothing
        ]


checksView : Model -> Html Msg
checksView model =
    case model.mode of
        ShipMode _ ->
            shipChecksView model

        PlotMode plot ->
            plotChecksView model plot


plotChecksView : Model -> PlotConfig -> Html Msg
plotChecksView model plot =
    let
        checks =
            plotChecks plot (Core.getDocument model.studio)
    in
    if List.isEmpty checks then
        text ""

    else
        div
            [ Attr.attribute "data-testid" "builder-plot-checks"
            , Attr.attribute "role" "status"
            , Attr.style "position" "absolute"
            , Attr.style "left" "max(8px, env(safe-area-inset-left))"
            , Attr.style "top" (px (canvasHeight model - 8))
            , Attr.style "transform" "translateY(-100%)"
            , Attr.style "z-index" "20"
            , Attr.style "display" "flex"
            , Attr.style "flex-direction" "column"
            , Attr.style "align-items" "flex-start"
            , Attr.style "gap" "6px"
            , Attr.style "max-width" "calc(100% - 16px)"
            , Attr.style "pointer-events" "none"
            ]
            (List.map (plotCheckRow model.language plot) checks)


plotCheckRow : Language -> PlotConfig -> PlotCheck -> Html Msg
plotCheckRow lang plot check =
    let
        label =
            case check of
                OutOfFootprint ->
                    let
                        ( sx, sz ) =
                            plot.footprintStuds
                    in
                    tr lang
                        ("Outside the " ++ String.fromInt sx ++ "×" ++ String.fromInt sz ++ " plot boundary.")
                        ("Tontin " ++ String.fromInt sx ++ "×" ++ String.fromInt sz ++ " rajan ulkopuolella.")

                TooTall ->
                    tr lang
                        ("Above the " ++ String.fromInt plot.maxHeightPlates ++ "-plate height limit.")
                        ("Yli " ++ String.fromInt plot.maxHeightPlates ++ " levyn korkeusrajan.")
    in
    div
        [ Attr.attribute "data-testid"
            (case check of
                OutOfFootprint ->
                    "builder-plot-check-footprint"

                TooTall ->
                    "builder-plot-check-height"
            )
        , Attr.style "display" "flex"
        , Attr.style "align-items" "center"
        , Attr.style "gap" "8px"
        , Attr.style "padding" "6px 10px"
        , Attr.style "border-radius" "10px"
        , Attr.style "background" "rgba(15, 23, 42, 0.88)"
        , Attr.style "border" "1px solid rgba(239, 68, 68, 0.7)"
        , Attr.style "font-size" "13px"
        , Attr.style "color" "#fecaca"
        ]
        [ span
            [ Attr.style "width" "8px"
            , Attr.style "height" "8px"
            , Attr.style "border-radius" "50%"
            , Attr.style "flex-shrink" "0"
            , Attr.style "background" "#ef4444"
            ]
            []
        , span [] [ text label ]
        ]


{-| The builder's prompts for `shipChecks`, at the bottom left of the 3D
view: one row per missing kind of part with its helper button. They do not
cover the view (only the buttons take taps) and go away once the part is on
board. Hidden while the evaluation drawer, which lists the same checks, is
open.
-}
shipChecksView : Model -> Html Msg
shipChecksView model =
    let
        checks =
            shipChecks (Core.getDocument model.studio)
    in
    if List.isEmpty checks || model.activeTab == ReviewTab then
        text ""

    else
        div
            [ Attr.attribute "data-testid" "builder-checks"
            , Attr.attribute "role" "status"
            , Attr.style "position" "absolute"
            , Attr.style "left" "max(8px, env(safe-area-inset-left))"
            , Attr.style "top" (px (canvasHeight model - 8))
            , Attr.style "transform" "translateY(-100%)"
            , Attr.style "z-index" "20"
            , Attr.style "display" "flex"
            , Attr.style "flex-direction" "column"
            , Attr.style "align-items" "flex-start"
            , Attr.style "gap" "6px"
            , Attr.style "max-width" "calc(100% - 16px)"
            , Attr.style "pointer-events" "none"
            ]
            (List.map (shipCheckRow model.language) checks)


shipCheckRow : Language -> ShipCheck -> Html Msg
shipCheckRow lang check =
    let
        texts =
            shipCheckText lang check
    in
    div
        [ Attr.attribute "data-testid" ("builder-check-" ++ shipCheckId check)
        , Attr.title texts.detail
        , Attr.style "display" "flex"
        , Attr.style "align-items" "center"
        , Attr.style "gap" "8px"
        , Attr.style "padding" "4px 4px 4px 10px"
        , Attr.style "border-radius" "10px"
        , Attr.style "background" "rgba(15, 23, 42, 0.86)"
        , Attr.style "border" "1px solid rgba(245, 158, 11, 0.6)"
        , Attr.style "font-size" "13px"
        , Attr.style "color" "#e2e8f0"
        ]
        [ span
            [ Attr.style "width" "8px"
            , Attr.style "height" "8px"
            , Attr.style "border-radius" "50%"
            , Attr.style "flex-shrink" "0"
            , Attr.style "background" "#f59e0b"
            ]
            []
        , span [ Attr.style "min-width" "0" ] [ text texts.title ]
        , case shipCheckFix check of
            Just fix ->
                shipCheckButton texts.button fix

            Nothing ->
                text ""
        ]


shipCheckButton : String -> Msg -> Html Msg
shipCheckButton label fix =
    button
        [ Attr.type_ "button"
        , onClick fix
        , Attr.attribute "aria-label" label
        , Attr.style "flex-shrink" "0"
        , Attr.style "padding" "4px 10px"
        , Attr.style "border-radius" "8px"
        , Attr.style "background" "rgba(15, 23, 42, 0.75)"
        , Attr.style "border" "1px solid rgba(250, 200, 10, 0.5)"
        , Attr.style "color" Brand.legoYellow
        , Attr.style "font-size" "12px"
        , Attr.style "font-weight" "800"
        , Attr.style "cursor" "pointer"
        , Attr.style "pointer-events" "auto"
        , Attr.style "touch-action" "manipulation"
        ]
        [ text ("+ " ++ label) ]


shipCheckId : ShipCheck -> String
shipCheckId check =
    case check of
        NoMast ->
            "mast"

        NoSail ->
            "sail"

        NoGuns ->
            "guns"

        UnsupportedSail ->
            "sail-support"


type EvalSeverity
    = EvalBlocker
    | EvalWarning
    | EvalBonus


type alias EvalHint =
    { severity : EvalSeverity
    , title : String
    , detail : Maybe String
    , fix : Maybe Msg
    }


{-| Drawer showing ship evaluation, seaworthiness rating, telemetry specs,
one-tap missing-part helpers (mast, sail, cannon: `shipChecks`), evaluation
hints with quick-fix buttons, and the Set Sail CTA (matching Brick Racer's
`viewReviewDrawer`).
-}
viewReviewDrawer : Model -> Html Msg
viewReviewDrawer model =
    let
        lang =
            model.language

        title =
            baseName lang model.base

        doc =
            Core.getDocument model.studio

        checks =
            shipChecks doc

        hasMast =
            not (List.member NoMast checks)

        hasSail =
            not (List.member NoSail checks)

        hasCannon =
            not (List.member NoGuns checks)

        spec =
            Ingest.ingestDocument title doc

        report =
            Analyze.analyzeShip spec

        hasBlocking =
            spec.hullPartCount < 2

        ready =
            not hasBlocking && hasMast && hasSail

        starCount =
            if hasBlocking then
                1

            else
                2
                    + (if hasMast then
                        1

                       else
                        0
                      )
                    + (if hasSail then
                        1

                       else
                        0
                      )
                    + (if hasCannon then
                        1

                       else
                        0
                      )

        statusChip =
            div
                [ Attr.style "padding" "4px 10px"
                , Attr.style "border-radius" "8px"
                , Attr.style "font-size" "11px"
                , Attr.style "font-weight" "800"
                , Attr.style "white-space" "nowrap"
                , Attr.style "background"
                    (if ready then
                        "rgba(34, 197, 94, 0.22)"

                     else if hasBlocking then
                        "rgba(239, 68, 68, 0.22)"

                     else
                        "rgba(245, 158, 11, 0.22)"
                    )
                , Attr.style "color"
                    (if ready then
                        "#22c55e"

                     else if hasBlocking then
                        "#ef4444"

                     else
                        "#f59e0b"
                    )
                ]
                [ text
                    (if ready then
                        tr lang "Ready to sail" "Purjehdusvalmis"

                     else if hasBlocking then
                        tr lang "Needs fix" "Korjausta vailla"

                     else
                        tr lang "Needs sails" "Kaipaa purjeita"
                    )
                ]

        stars =
            div
                [ Attr.attribute "role" "img"
                , Attr.attribute "aria-label" (tr lang "Quality" "Laatu" ++ ": " ++ String.fromInt starCount ++ " / 5")
                , Attr.style "display" "flex"
                , Attr.style "gap" "4px"
                , Attr.style "font-size" "28px"
                , Attr.style "line-height" "1"
                ]
                (List.map
                    (\n ->
                        span
                            [ Attr.style "color"
                                (if n <= starCount then
                                    "#facc15"

                                 else
                                    "#334155"
                                )
                            ]
                            [ text "★" ]
                    )
                    (List.range 1 5)
                )

        fact lbl val =
            div
                [ Attr.style "flex" "1"
                , Attr.style "min-width" "0"
                , Attr.style "padding" "8px 10px"
                , Attr.style "border-radius" "10px"
                , Attr.style "background" "rgba(15, 23, 42, 0.75)"
                , Attr.style "border" "1px solid rgba(255, 255, 255, 0.08)"
                ]
                [ div [ Attr.style "font-size" "11px", Attr.style "color" "#94a3b8" ] [ text lbl ]
                , div [ Attr.style "font-size" "15px", Attr.style "font-weight" "800", Attr.style "color" Brand.legoWhite, Attr.style "overflow-wrap" "anywhere" ] [ text val ]
                ]

        -- Icon button that adds missing parts, drawn with the target part's real
        -- LDraw thumbnail (matching Brick Racer's helperBtn).
        helperBtn label thumbFile fixMsg =
            button
                [ Attr.type_ "button"
                , onClick fixMsg
                , Attr.title label
                , Attr.attribute "aria-label" label
                , Attr.style "position" "relative"
                , Attr.style "width" "56px"
                , Attr.style "height" "56px"
                , Attr.style "padding" "4px"
                , Attr.style "display" "flex"
                , Attr.style "align-items" "center"
                , Attr.style "justify-content" "center"
                , Attr.style "border-radius" "10px"
                , Attr.style "background" "rgba(15, 23, 42, 0.75)"
                , Attr.style "border" "1px solid rgba(250, 200, 10, 0.5)"
                , Attr.style "cursor" "pointer"
                ]
                [ case Dict.get (PartCard.thumbnailKey thumbFile model.colour) model.thumbnails of
                    Just url ->
                        Html.img
                            [ Attr.src url
                            , Attr.alt label
                            , Attr.style "max-width" "100%"
                            , Attr.style "max-height" "100%"
                            , Attr.style "object-fit" "contain"
                            ]
                            []

                    Nothing ->
                        span [ Attr.style "font-size" "18px" ] [ text "⛵" ]
                , span
                    [ Attr.style "position" "absolute"
                    , Attr.style "top" "-6px"
                    , Attr.style "right" "-6px"
                    , Attr.style "width" "18px"
                    , Attr.style "height" "18px"
                    , Attr.style "border-radius" "50%"
                    , Attr.style "display" "flex"
                    , Attr.style "align-items" "center"
                    , Attr.style "justify-content" "center"
                    , Attr.style "background" Brand.legoYellow
                    , Attr.style "color" Brand.legoBlack
                    , Attr.style "font-size" "13px"
                    , Attr.style "font-weight" "900"
                    ]
                    [ text "+" ]
                ]

        checkThumb check =
            case check of
                NoMast ->
                    "3957a.dat"

                NoSail ->
                    "3622.dat"

                NoGuns ->
                    "32828.dat"

                UnsupportedSail ->
                    "3622.dat"

        missingButtons =
            List.filterMap
                (\check -> shipCheckFix check |> Maybe.map (helperBtn (shipCheckText lang check).button (checkThumb check)))
                checks

        missingSection =
            if List.isEmpty missingButtons then
                text ""

            else
                div [ Attr.style "display" "flex", Attr.style "flex-direction" "column", Attr.style "gap" "6px" ]
                    [ sectionLabel (tr lang "Missing parts" "Puuttuvat osat")
                    , div [ Attr.style "display" "flex", Attr.style "flex-wrap" "wrap", Attr.style "gap" "8px" ] missingButtons
                    ]

        hints : List EvalHint
        hints =
            List.filterMap identity
                [ if hasBlocking then
                    Just
                        { severity = EvalBlocker
                        , title = tr lang "Insufficient hull volume to float" "Liian vähän runkoa kellumiseen"
                        , detail = Just (tr lang "Add hull bricks or slopes to form a buoyant hull." "Lisää runkopalikoita tai viisteitä kantavaksi rungoksi.")
                        , fix = Just (AddPartList [ "3001.dat", "3039.dat" ])
                        }

                  else
                    Nothing
                ]
                ++ List.map
                    (\check ->
                        let
                            texts =
                                shipCheckText lang check
                        in
                        { severity = EvalWarning
                        , title = texts.title
                        , detail = Just texts.detail
                        , fix = shipCheckFix check
                        }
                    )
                    checks
                ++ List.filterMap identity
                    [ if hasMast && hasSail then
                        Just
                            { severity = EvalBonus
                            , title =
                                if report.sailAreaDisplacementRatio > 20.0 then
                                    tr lang "Corsair rig — swift in light and moderate winds" "Korsaaritakila — nopea kevyessä ja kohtalaisessa tuulessa"

                                else
                                    tr lang "Galleon rig — steady and forgiving in heavy seas" "Kaljuunatakila — vakaa kovassa merenkäynnissä"
                            , detail =
                                Just
                                    (tr lang
                                        ("Sail area: " ++ String.fromInt (round spec.sailAreaSqMeters) ++ " m² • Hull speed: " ++ String.fromInt (round report.maxHullSpeedKnots) ++ " kn")
                                        ("Purjepinta-ala: " ++ String.fromInt (round spec.sailAreaSqMeters) ++ " m² • Runkonopeus: " ++ String.fromInt (round report.maxHullSpeedKnots) ++ " solmua")
                                    )
                            , fix = Nothing
                            }

                      else
                        Nothing
                    , if hasCannon then
                        Just
                            { severity = EvalBonus
                            , title =
                                tr lang
                                    ("Broadside battery ready (" ++ String.fromInt spec.cannonCount ++ " cannons)")
                                    ("Täyslaidallinen valmiina (" ++ String.fromInt spec.cannonCount ++ " tykkiä)")
                            , detail = Just (tr lang "Tap water or press Space while sailing to fire." "Napauta vettä tai paina välilyöntiä purjehtiessa ampuaksesi.")
                            , fix = Nothing
                            }

                      else
                        Nothing
                    ]

        severityColour sev =
            case sev of
                EvalBlocker ->
                    "#ef4444"

                EvalWarning ->
                    "#f59e0b"

                EvalBonus ->
                    "#22c55e"

        fixButton fixMsg =
            button
                [ Attr.type_ "button"
                , onClick fixMsg
                , Attr.style "flex-shrink" "0"
                , Attr.style "padding" "4px 10px"
                , Attr.style "border-radius" "8px"
                , Attr.style "background" "rgba(15, 23, 42, 0.75)"
                , Attr.style "border" "1px solid rgba(250, 200, 10, 0.5)"
                , Attr.style "color" Brand.legoYellow
                , Attr.style "font-size" "12px"
                , Attr.style "font-weight" "800"
                , Attr.style "cursor" "pointer"
                ]
                [ text (tr lang "Add" "Lisää") ]

        issuesSection =
            if List.isEmpty hints then
                div [ Attr.style "font-size" "13px", Attr.style "color" "#22c55e" ]
                    [ text (tr lang "No issues found" "Ei huomautuksia") ]

            else
                div [ Attr.style "display" "flex", Attr.style "flex-direction" "column", Attr.style "gap" "6px" ]
                    (List.map
                        (\hint ->
                            div
                                [ Attr.style "display" "flex"
                                , Attr.style "align-items" "center"
                                , Attr.style "gap" "8px"
                                , Attr.style "font-size" "13px"
                                , Attr.style "color" "#e2e8f0"
                                ]
                                [ span
                                    [ Attr.style "width" "8px"
                                    , Attr.style "height" "8px"
                                    , Attr.style "border-radius" "50%"
                                    , Attr.style "flex-shrink" "0"
                                    , Attr.style "background" (severityColour hint.severity)
                                    ]
                                    []
                                , div [ Attr.style "display" "flex", Attr.style "flex-direction" "column", Attr.style "gap" "2px", Attr.style "flex" "1", Attr.style "min-width" "0" ]
                                    [ text hint.title
                                    , case hint.detail of
                                        Just detail ->
                                            span [ Attr.style "font-size" "11px", Attr.style "color" "#94a3b8" ] [ text detail ]

                                        Nothing ->
                                            text ""
                                    ]
                                , case hint.fix of
                                    Just fixMsg ->
                                        fixButton fixMsg

                                    Nothing ->
                                        text ""
                                ]
                        )
                        hints
                    )
    in
    div (drawerStyle (drawerHeight model 280) ++ [ Attr.attribute "data-testid" "review-drawer" ])
        [ div [ Attr.style "display" "flex", Attr.style "flex-direction" "column", Attr.style "gap" "12px", Attr.style "height" "100%", Attr.style "overflow-y" "auto" ]
            [ div [ Attr.style "display" "flex", Attr.style "align-items" "center", Attr.style "justify-content" "space-between", Attr.style "gap" "8px" ]
                [ h3 [ Attr.style "font-size" "14px", Attr.style "font-weight" "800", Attr.style "color" Brand.legoYellow, Attr.style "margin" "0" ]
                    [ text title ]
                , statusChip
                ]
            , stars
            , div [ Attr.style "display" "flex", Attr.style "gap" "8px" ]
                [ fact (tr lang "Sails" "Purjeet") (String.fromInt spec.sailPartCount ++ tr lang " pcs" " kpl")
                , fact (tr lang "Cannons" "Tykit") (String.fromInt spec.cannonCount ++ tr lang " pcs" " kpl")
                , fact (tr lang "Displacement" "Uppouma") (String.fromInt (round spec.mass) ++ " kg")
                ]
            , missingSection
            , issuesSection
            , if not hasBlocking then
                button
                    [ Attr.type_ "button"
                    , onClick Finish
                    , Attr.style "width" "100%"
                    , Attr.style "padding" "10px 16px"
                    , Attr.style "border-radius" "12px"
                    , Attr.style "background" Brand.legoYellow
                    , Attr.style "color" Brand.legoBlack
                    , Attr.style "font-size" "14px"
                    , Attr.style "font-weight" "800"
                    , Attr.style "cursor" "pointer"
                    , Attr.style "border" "none"
                    , Attr.style "display" "flex"
                    , Attr.style "align-items" "center"
                    , Attr.style "justify-content" "center"
                    , Attr.style "gap" "8px"
                    , Attr.style "box-shadow" "0 4px 14px rgba(0, 0, 0, 0.3)"
                    ]
                    [ FeatherIcons.play |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml []
                    , span [] [ text (tr lang "Use this ship" "Käytä tätä laivaa") ]
                    ]

              else
                text ""
            ]
        ]


{-| The hulls drawer's button that opens a build (a link or LDraw text) from
the clipboard (`PasteFromClipboard`), placed before the camera button.
-}
pasteClipboardButton : Language -> Html Msg
pasteClipboardButton lang =
    button
        [ Attr.type_ "button"
        , onClick PasteFromClipboard
        , Attr.attribute "data-testid" "paste-clipboard"
        , Attr.attribute "aria-label" (T.pasteFromClipboard lang)
        , Attr.title (T.pasteFromClipboard lang)
        , Attr.style "width" "40px"
        , Attr.style "height" "40px"
        , Attr.style "flex-shrink" "0"
        , Attr.style "display" "flex"
        , Attr.style "align-items" "center"
        , Attr.style "justify-content" "center"
        , Attr.style "border-radius" "8px"
        , Attr.style "background" "rgba(15, 23, 42, 0.8)"
        , Attr.style "color" Brand.legoWhite
        , Attr.style "cursor" "pointer"
        , Attr.style "border" "1px solid rgba(148, 163, 184, 0.3)"
        , Attr.style "touch-action" "manipulation"
        ]
        [ FeatherIcons.clipboard |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [] ]


{-| The hulls drawer's button that opens the camera to scan a build shared
from another device.
-}
scanQrButton : Language -> Html Msg
scanQrButton lang =
    button
        [ Attr.type_ "button"
        , onClick OpenQrScanner
        , Attr.attribute "data-testid" "scan-qr"
        , Attr.attribute "aria-label" (T.qrScanButton lang)
        , Attr.title (T.qrScanButton lang)
        , Attr.style "width" "40px"
        , Attr.style "height" "40px"
        , Attr.style "flex-shrink" "0"
        , Attr.style "display" "flex"
        , Attr.style "align-items" "center"
        , Attr.style "justify-content" "center"
        , Attr.style "border-radius" "8px"
        , Attr.style "background" "rgba(15, 23, 42, 0.8)"
        , Attr.style "color" Brand.legoWhite
        , Attr.style "cursor" "pointer"
        , Attr.style "border" "1px solid rgba(148, 163, 184, 0.3)"
        , Attr.style "touch-action" "manipulation"
        ]
        [ FeatherIcons.camera |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [] ]


{-| The remove (x) button of a saved build's card.
-}
removeBuildButton : Language -> String -> String -> Html Msg
removeBuildButton lang code hullName =
    button
        [ Attr.type_ "button"
        , onClick (RemoveBuild code)
        , Attr.attribute "data-testid" "remove-build"
        , Attr.attribute "aria-label" (T.removeBuildLabel lang hullName)
        , Attr.title (T.removeBuildLabel lang hullName)
        , Attr.style "position" "absolute"
        , Attr.style "top" "6px"
        , Attr.style "right" "6px"
        , Attr.style "width" "28px"
        , Attr.style "height" "28px"
        , Attr.style "border-radius" "50%"
        , Attr.style "border" "1px solid rgba(148, 163, 184, 0.4)"
        , Attr.style "background" "rgba(7, 12, 20, 0.85)"
        , Attr.style "color" Brand.legoWhite
        , Attr.style "cursor" "pointer"
        , Attr.style "display" "flex"
        , Attr.style "align-items" "center"
        , Attr.style "justify-content" "center"
        , Attr.style "touch-action" "manipulation"
        ]
        [ FeatherIcons.x |> FeatherIcons.withSize 14 |> FeatherIcons.toHtml [] ]


sectionLabel : String -> Html msg
sectionLabel label =
    div [ Attr.style "font-size" "11px", Attr.style "font-weight" "800", Attr.style "color" "#94a3b8", Attr.style "text-transform" "uppercase", Attr.style "letter-spacing" "0.5px" ]
        [ text label ]


drawerStyle : Int -> List (Html.Attribute Msg)
drawerStyle heightPx =
    [ Attr.style "position" "absolute"
    , Attr.style "left" "0"
    , Attr.style "right" "0"
    , Attr.style "bottom" "0"
    , Attr.style "height" (px heightPx)
    , Attr.style "box-sizing" "border-box"
    , Attr.style "padding" "12px max(16px, env(safe-area-inset-right)) max(12px, env(safe-area-inset-bottom)) max(16px, env(safe-area-inset-left))"
    , Attr.style "background" "rgba(5, 19, 29, 0.96)"
    , Attr.style "border-top" "1px solid rgba(255, 255, 255, 0.15)"
    , Attr.style "box-shadow" "0 -4px 16px rgba(0, 0, 0, 0.4)"
    ]


{-| Whether a part matches the catalog filter: by its English or Finnish
name, or by its number.
-}
matchesFilter : String -> PartEntry -> Bool
matchesFilter query entry =
    let
        q =
            String.toLower (String.trim query)
    in
    (q == "")
        || String.contains q (String.toLower entry.nameEn)
        || String.contains q (String.toLower entry.nameFi)
        || String.contains q (String.replace ".dat" "" entry.file)


iconButton : Model -> String -> Maybe Button -> FeatherIcons.Icon -> Maybe Msg -> Html Msg
iconButton model label maybeBtn icon maybeMsg =
    let
        baseIcon =
            icon |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml []
    in
    button
        (buttonStyle (maybeMsg /= Nothing)
            ++ [ Attr.attribute "aria-label" label
               , Attr.title label
               , Attr.disabled (maybeMsg == Nothing)
               ]
            ++ (case maybeMsg of
                    Just msg ->
                        [ onClick msg
                        ]

                    Nothing ->
                        []
               )
        )
        [ case maybeBtn of
            Just btn ->
                XboxHints.smallHintOrIcon model.xboxConnected btn baseIcon

            Nothing ->
                baseIcon
        ]


buttonStyle : Bool -> List (Html.Attribute Msg)
buttonStyle enabled =
    [ Attr.type_ "button"
    , Attr.style "pointer-events" "auto"
    , Attr.style "display" "inline-flex"
    , Attr.style "align-items" "center"
    , Attr.style "justify-content" "center"
    , Attr.style "min-width" "40px"
    , Attr.style "height" "40px"
    , Attr.style "flex-shrink" "0"
    , Attr.style "border-radius" "12px"
    , Attr.style "border" "1px solid rgba(148, 163, 184, 0.35)"
    , Attr.style "background" "rgba(15, 23, 42, 0.82)"
    , Attr.style "color" "#f8fafc"
    , Attr.style "cursor"
        (if enabled then
            "pointer"

         else
            "default"
        )
    , Attr.style "opacity"
        (if enabled then
            "1"

         else
            "0.4"
        )
    , Attr.style "touch-action" "manipulation"
    ]


enabledIf : Bool -> Msg -> Maybe Msg
enabledIf condition msg =
    if condition then
        Just msg

    else
        Nothing


px : Int -> String
px n =
    String.fromInt n ++ "px"


{-| The hull's name in the player's language.
-}
baseName : Language -> Base -> String
baseName lang base =
    tr lang base.nameEn base.nameFi


isPlotMode : Model -> Bool
isPlotMode model =
    case model.mode of
        PlotMode _ ->
            True

        ShipMode _ ->
            False


lockedBaseNotice : Model -> String
lockedBaseNotice model =
    if isPlotMode model then
        keepFoundationText model.language

    else
        keepBaseText model.language


keepFoundationText : Language -> String
keepFoundationText lang =
    tr lang "The plot foundation is locked and cannot be moved or removed." "Tontin pohjalevy on lukittu, eikä sitä voi siirtää tai poistaa."


keepBaseText : Language -> String
keepBaseText lang =
    tr lang "The hull stays in one piece. To take it apart, select it and press the group lock." "Runko pysyy yhtenä kappaleena. Pura se valitsemalla runko ja painamalla ryhmälukkoa."


keepBaseColours : Language -> String
keepBaseColours lang =
    tr lang "The hull keeps its colours. Pick a part you added to colour it." "Runko pitää värinsä. Valitse lisäämäsi osa värittääksesi sen."


budgetExceededText : Language -> PlotConfig -> String
budgetExceededText lang plot =
    tr lang
        ("Not enough coins! Budget: " ++ String.fromInt plot.budgetCoins ++ " (1 brick = 1 coin).")
        ("Kolikot eivät riitä! Budjetti: " ++ String.fromInt plot.budgetCoins ++ " (1 palikka = 1 kolikko).")


plotBlockedText : Language -> List PlotCheck -> String
plotBlockedText lang checks =
    if List.member OutOfFootprint checks then
        tr lang "Move all bricks inside the plot boundary before finishing." "Siirrä kaikki palikat tontin sisäpuolelle ennen lopettamista."

    else
        tr lang "Lower bricks within the plot height limit before finishing." "Madalla rakennelma korkeusrajan alle ennen lopettamista."


tr : Language -> String -> String -> String
tr lang en fi =
    case lang of
        Fi ->
            fi

        En ->
            en


cursorOutlineAttrs : Bool -> List (Html.Attribute msg)
cursorOutlineAttrs isCursor =
    if isCursor then
        [ Attr.style "outline" ("3px solid " ++ Brand.legoYellow)
        , Attr.style "outline-offset" "2px"
        , Attr.style "box-shadow" "0 0 12px rgba(250, 200, 10, 0.5)"
        ]

    else
        []


{-| Tell the builder whether an Xbox controller is connected so toolbar icons
switch to Xbox button hints.
-}
setXboxConnected : Bool -> Model -> Model
setXboxConnected connected model =
    { model | xboxConnected = connected }


{-| Smoothly orbit and zoom the 3D builder camera from the Xbox Right Stick and
unselected `LT` / `RT` analog triggers, and repeat held `Left Stick` / `D-Pad`
directions after `repeatInitialDelay`.
-}
tickGamepad : Float -> Gamepad.State -> Model -> ( Model, Cmd Msg )
tickGamepad dtSec pad model =
    if not pad.connected then
        ( { model | gamepadRepeat = Nothing, yButtonState = YIdle }, Cmd.none )

    else
        let
            yawDelta =
                if not model.helpOpen && abs pad.rightX >= 0.05 then
                    pad.rightX * dtSec * 2.4

                else
                    0

            pitchDelta =
                if not model.helpOpen && abs pad.rightY >= 0.05 then
                    -pad.rightY * dtSec * 1.8

                else
                    0

            canZoom =
                not model.helpOpen
                    && model.activeTab
                    == BuildBricksTab
                    && not (Core.hasSelection model.studio)

            ltEff =
                if canZoom && pad.lt > 0.08 then
                    pad.lt

                else
                    0

            rtEff =
                if canZoom && pad.rt > 0.08 then
                    pad.rt

                else
                    0

            zoomAxis =
                ltEff - rtEff

            zoomRatio =
                if abs zoomAxis > 0.001 then
                    e ^ (zoomAxis * dtSec * 1.4)

                else
                    0

            camModel =
                if yawDelta /= 0 || pitchDelta /= 0 || zoomRatio /= 0 then
                    { model | studio = Core.orbitCamera yawDelta pitchDelta zoomRatio model.studio }

                else
                    model
        in
        if model.helpOpen || pad.y then
            ( { camModel | gamepadRepeat = Nothing }, Cmd.none )

        else
            case heldDirection pad of
                Just ( src, dir ) ->
                    case camModel.gamepadRepeat of
                        Just rep ->
                            if rep.source == src && rep.dir == dir then
                                if rep.remaining - dtSec <= 0 then
                                    let
                                        ( stepped, cmd ) =
                                            applyDirectionStep src dir camModel
                                    in
                                    ( { stepped | gamepadRepeat = Just { rep | remaining = repeatInterval } }
                                    , cmd
                                    )

                                else
                                    ( { camModel | gamepadRepeat = Just { rep | remaining = rep.remaining - dtSec } }
                                    , Cmd.none
                                    )

                            else
                                ( { camModel | gamepadRepeat = Just { source = src, dir = dir, remaining = repeatInitialDelay } }
                                , Cmd.none
                                )

                        Nothing ->
                            ( { camModel | gamepadRepeat = Just { source = src, dir = dir, remaining = repeatInitialDelay } }
                            , Cmd.none
                            )

                Nothing ->
                    ( { camModel | gamepadRepeat = Nothing }, Cmd.none )


heldDirection : Gamepad.State -> Maybe ( RepeatSource, RepeatDir )
heldDirection pad =
    if pad.dpadLeft then
        Just ( FromDPad, RepeatLeft )

    else if pad.dpadRight then
        Just ( FromDPad, RepeatRight )

    else if pad.dpadUp then
        Just ( FromDPad, RepeatUp )

    else if pad.dpadDown then
        Just ( FromDPad, RepeatDown )

    else if max (abs pad.leftX) (abs pad.leftY) >= 0.55 then
        if abs pad.leftX >= abs pad.leftY then
            if pad.leftX < 0 then
                Just ( FromStick, RepeatLeft )

            else
                Just ( FromStick, RepeatRight )

        else if pad.leftY < 0 then
            Just ( FromStick, RepeatUp )

        else
            Just ( FromStick, RepeatDown )

    else
        Nothing


edgeDirection : Gamepad.Edges -> Maybe ( RepeatSource, RepeatDir )
edgeDirection edges =
    if edges.dpadLeft then
        Just ( FromDPad, RepeatLeft )

    else if edges.dpadRight then
        Just ( FromDPad, RepeatRight )

    else if edges.dpadUp then
        Just ( FromDPad, RepeatUp )

    else if edges.dpadDown then
        Just ( FromDPad, RepeatDown )

    else if edges.stickLeft then
        Just ( FromStick, RepeatLeft )

    else if edges.stickRight then
        Just ( FromStick, RepeatRight )

    else if edges.stickUp then
        Just ( FromStick, RepeatUp )

    else if edges.stickDown then
        Just ( FromStick, RepeatDown )

    else
        Nothing


categoriesFor : Model -> List Editor.PartCategory
categoriesFor model =
    case model.mode of
        PlotMode _ ->
            Editor.plotPartCategories

        ShipMode _ ->
            Editor.partCategories


allDrawerParts : Model -> List PartEntry
allDrawerParts model =
    categoriesFor model
        |> List.concatMap (\cat -> List.filter (matchesFilter model.catalogFilter) cat.parts)


catalogCategoryStarts : Model -> List Int
catalogCategoryStarts model =
    categoriesFor model
        |> List.filter (\cat -> not (List.isEmpty (List.filter (matchesFilter model.catalogFilter) cat.parts)))
        |> List.foldl
            (\cat ( offset, starts ) ->
                ( offset + List.length (List.filter (matchesFilter model.catalogFilter) cat.parts)
                , starts ++ [ offset ]
                )
            )
            ( 0, [] )
        |> Tuple.second


catalogCols : Model -> Int
catalogCols model =
    max 1 ((model.width - 40) // 118)


stepIndex : Int -> Int -> Int -> Int
stepIndex dir len cur =
    if len <= 0 then
        0

    else
        modBy len (cur + dir)


jumpAllBricksCategory : Int -> Model -> Model
jumpAllBricksCategory dir model =
    let
        total =
            List.length (allDrawerParts model)

        starts =
            catalogCategoryStarts model

        cur =
            stepIndex 0 total model.drawerCursor

        nextCursor =
            if dir > 0 then
                starts
                    |> List.filter (\s -> s > cur)
                    |> List.head
                    |> Maybe.withDefault 0

            else
                starts
                    |> List.filter (\s -> s < cur)
                    |> List.reverse
                    |> List.head
                    |> Maybe.withDefault (List.maximum starts |> Maybe.withDefault 0)
    in
    { model | drawerCursor = nextCursor }


selectionLabel : Model -> Maybe String
selectionLabel model =
    let
        allEntries =
            Editor.plotPartCategories
                |> List.concatMap .parts
                |> (\extra -> Editor.parts ++ extra)

        doc =
            Core.getDocument model.studio
    in
    Document.mainPlacements doc
        |> List.filter (\p -> Set.member p.id model.studio.selection)
        |> List.head
        |> Maybe.map
            (\p ->
                if Editor.isBasePlacement model.base p then
                    if isPlotMode model then
                        tr model.language "Foundation" "Pohjalevy"

                    else
                        baseName model.language model.base

                else
                    allEntries
                        |> List.filter (\e -> e.file == p.part)
                        |> List.head
                        |> Maybe.map (\e -> tr model.language e.nameEn e.nameFi)
                        |> Maybe.withDefault (String.replace ".dat" "" p.part)
            )


cycleActivePart : Int -> Model -> ( Model, Cmd Msg )
cycleActivePart dir model =
    let
        entries =
            categoriesFor model |> List.concatMap .parts

        count =
            List.length entries

        curIdx =
            entries
                |> List.indexedMap Tuple.pair
                |> List.filter (\( _, e ) -> e.file == model.activePart)
                |> List.head
                |> Maybe.map Tuple.first
                |> Maybe.withDefault 0

        nextEntry =
            entries
                |> List.drop (modBy (max 1 count) (curIdx + dir))
                |> List.head

        nextFile =
            Maybe.map .file nextEntry |> Maybe.withDefault model.activePart

        partLabel =
            Maybe.map (\e -> tr model.language e.nameEn e.nameFi) nextEntry
                |> Maybe.withDefault nextFile
    in
    ( { model | activePart = nextFile, notice = Just partLabel }, Cmd.none )


cyclePartCategory : Int -> Model -> ( Model, Cmd Msg )
cyclePartCategory dir model =
    let
        categories =
            categoriesFor model
                |> List.filter (\cat -> not (List.isEmpty cat.parts))

        count =
            List.length categories

        curIdx =
            categories
                |> List.indexedMap Tuple.pair
                |> List.filter (\( _, cat ) -> List.any (\e -> e.file == model.activePart) cat.parts)
                |> List.head
                |> Maybe.map Tuple.first
                |> Maybe.withDefault 0

        nextCategory =
            categories
                |> List.drop (modBy (max 1 count) (curIdx + dir))
                |> List.head
    in
    case nextCategory |> Maybe.andThen (.parts >> List.head) of
        Just entry ->
            let
                catTitle =
                    nextCategory
                        |> Maybe.map (\c -> tr model.language c.titleEn c.titleFi ++ ": ")
                        |> Maybe.withDefault ""

                partLabel =
                    tr model.language entry.nameEn entry.nameFi
            in
            ( { model | activePart = entry.file, notice = Just (catTitle ++ partLabel) }, Cmd.none )

        Nothing ->
            ( model, Cmd.none )


cycleColour : Int -> Model -> ( Model, Cmd Msg )
cycleColour dir model =
    let
        paletteList =
            if isPlotMode model then
                Editor.plotPalette

            else
                Editor.palette

        codes =
            List.map .code paletteList

        count =
            List.length codes

        curIdx =
            codes
                |> List.indexedMap Tuple.pair
                |> List.filter (\( _, c ) -> c == model.colour)
                |> List.head
                |> Maybe.map Tuple.first
                |> Maybe.withDefault 0

        nextCode =
            codes
                |> List.drop (modBy (max 1 count) (curIdx + dir))
                |> List.head
                |> Maybe.withDefault model.colour

        ( next, cmd, _ ) =
            update (PickColour nextCode) model
    in
    ( next, cmd )


cycleSelection : Int -> Model -> ( Model, Cmd Msg )
cycleSelection dir model =
    let
        doc =
            Core.getDocument model.studio

        placements =
            Document.mainPlacements doc
                |> (if isPlotMode model then
                        List.filter (not << isLockedBase model)

                    else
                        identity
                   )

        ids =
            List.map .id placements

        count =
            List.length ids
    in
    if count <= 0 then
        ( model, Cmd.none )

    else
        let
            idSet =
                Set.fromList ids

            anchorIds =
                if Set.isEmpty model.studio.selection then
                    Set.intersect model.lastSelectedIds idSet

                else
                    model.studio.selection

            anchorIdx =
                ids
                    |> List.indexedMap Tuple.pair
                    |> List.filter (\( _, id ) -> Set.member id anchorIds)
                    |> List.head
                    |> Maybe.map Tuple.first

            nextIdx =
                case anchorIdx of
                    Just idx ->
                        modBy count (idx + dir)

                    Nothing ->
                        if dir < 0 then
                            count - 1

                        else
                            0
        in
        case ids |> List.drop nextIdx |> List.head of
            Just targetId ->
                let
                    ( next, cmd ) =
                        runCore (Core.update (Core.SelectOnly targetId)) model

                    withNotice =
                        { next | notice = selectionLabel next }
                in
                ( rememberSelection withNotice, cmd )

            Nothing ->
                ( model, Cmd.none )


reselectLastOrLatest : Model -> ( Model, Cmd Msg )
reselectLastOrLatest model =
    let
        doc =
            Core.getDocument model.studio

        existingIds =
            Document.mainPlacements doc
                |> List.map .id
                |> Set.fromList

        retained =
            Set.intersect model.lastSelectedIds existingIds
    in
    if Set.isEmpty retained then
        cycleSelection -1 model

    else
        let
            ( next, cmd ) =
                runCore (Core.update (Core.Select retained)) model

            withNotice =
                { next | notice = selectionLabel next }
        in
        ( rememberSelection withNotice, cmd )


nudgeSelection : StudioShortcuts.NudgeDirection -> Model -> ( Model, Cmd Msg )
nudgeSelection dir model =
    runCore (MoveMode.withoutLockedBase (isLockedBase model) (MoveMode.moveSelected model.stepSize dir)) model


applyDirectionStep : RepeatSource -> RepeatDir -> Model -> ( Model, Cmd Msg )
applyDirectionStep source dir model =
    let
        delta =
            case dir of
                RepeatLeft ->
                    -1

                RepeatRight ->
                    1

                RepeatUp ->
                    -1

                RepeatDown ->
                    1

        foundationLocked =
            baseSelected model && isPlotMode model
    in
    case model.activeTab of
        AllBricksTab ->
            let
                total =
                    List.length (allDrawerParts model)

                cursorDelta =
                    case dir of
                        RepeatLeft ->
                            -1

                        RepeatRight ->
                            1

                        RepeatUp ->
                            -(catalogCols model)

                        RepeatDown ->
                            catalogCols model
            in
            ( { model | drawerCursor = stepIndex cursorDelta total model.drawerCursor }, Cmd.none )

        BasesTab ->
            let
                total =
                    List.length (List.filter (savedHere model) (BuildHistory.entries model.history))
                        + List.length Editor.bases
            in
            ( { model | drawerCursor = stepIndex delta total model.drawerCursor }, Cmd.none )

        BuildingsTab ->
            let
                total =
                    List.length (List.filter (savedHere model) (BuildHistory.entries model.history))
            in
            ( { model | drawerCursor = stepIndex delta total model.drawerCursor }, Cmd.none )

        BuildBricksTab ->
            case source of
                FromDPad ->
                    case dir of
                        RepeatLeft ->
                            cycleActivePart -1 model

                        RepeatRight ->
                            cycleActivePart 1 model

                        RepeatUp ->
                            cycleColour -1 model

                        RepeatDown ->
                            cycleColour 1 model

                FromStick ->
                    if Core.hasSelection model.studio && not foundationLocked then
                        let
                            nudgeDir =
                                case dir of
                                    RepeatLeft ->
                                        StudioShortcuts.Left

                                    RepeatRight ->
                                        StudioShortcuts.Right

                                    RepeatUp ->
                                        StudioShortcuts.Away

                                    RepeatDown ->
                                        StudioShortcuts.Toward
                        in
                        nudgeSelection nudgeDir model

                    else
                        case dir of
                            RepeatLeft ->
                                cycleSelection -1 model

                            RepeatRight ->
                                cycleSelection 1 model

                            RepeatUp ->
                                cyclePartCategory -1 model

                            RepeatDown ->
                                cyclePartCategory 1 model

        _ ->
            ( model, Cmd.none )


{-| Handle discrete Xbox controller button and stick-flick events across both
`ShipMode` and `PlotMode` and all builder tabs and modals.
-}
handleGamepad : Gamepad.State -> Gamepad.Edges -> Model -> ( Model, Cmd Msg, Outcome )
handleGamepad pad edges model =
    let
        stay m =
            ( m, Cmd.none, Stay )

        onBase =
            baseSelected model

        foundationLocked =
            onBase && isPlotMode model

        ( model0, releaseCmd, releaseOutcome ) =
            case model.yButtonState of
                YHeld { usedChord } ->
                    if not pad.y then
                        let
                            cleared =
                                { model | yButtonState = YIdle }
                        in
                        if not usedChord && not cleared.helpOpen && cleared.activeTab == BuildBricksTab && Core.hasSelection cleared.studio && not foundationLocked then
                            update (Turn TurnRight) cleared

                        else
                            ( cleared, Cmd.none, Stay )

                    else
                        ( model, Cmd.none, Stay )

                YIdle ->
                    ( model, Cmd.none, Stay )
    in
    if releaseOutcome /= Stay then
        ( model0, releaseCmd, releaseOutcome )

    else
        let
            tabOrder =
                case model0.mode of
                    PlotMode _ ->
                        [ BuildBricksTab, AllBricksTab, BuildingsTab, ShareTab ]

                    ShipMode _ ->
                        [ BuildBricksTab, AllBricksTab, BasesTab, ShareTab, ReviewTab ]

            cycleTab dir m =
                let
                    idx =
                        tabOrder
                            |> List.indexedMap Tuple.pair
                            |> List.filter (\( _, t ) -> t == m.activeTab)
                            |> List.head
                            |> Maybe.map Tuple.first
                            |> Maybe.withDefault 0

                    count =
                        List.length tabOrder

                    nextIdx =
                        modBy count (idx + dir)

                    nextTab =
                        tabOrder
                            |> List.drop nextIdx
                            |> List.head
                            |> Maybe.withDefault BuildBricksTab
                in
                update (SelectTab nextTab) { m | drawerCursor = 0, gamepadRepeat = Nothing, yButtonState = YIdle }

            cycleStepSize m =
                let
                    nextSize =
                        case m.stepSize of
                            Stud ->
                                HalfStud

                            HalfStud ->
                                Bit

                            Bit ->
                                Stud

                    stepText =
                        case nextSize of
                            Stud ->
                                tr m.language "Step: 1 stud" "Askel: 1 nuppi"

                            HalfStud ->
                                tr m.language "Step: ½ stud" "Askel: ½ nuppi"

                            Bit ->
                                tr m.language "Step: fine" "Askel: hieno"
                in
                stay
                    { m
                        | stepSize = nextSize
                        , studio = Core.setFineMove (nextSize == Bit) m.studio
                        , notice = Just stepText
                    }

            batchWithRelease nextTuple =
                let
                    ( nextM, nextCmd, nextOut ) =
                        nextTuple
                in
                ( nextM, Cmd.batch [ releaseCmd, nextCmd ], nextOut )
        in
        batchWithRelease
            (if model0.helpOpen then
                if edges.b || edges.back || edges.start then
                    update CloseModal model0

                else if edges.a then
                    update Finish { model0 | helpOpen = False }

                else if edges.x then
                    update Leave model0

                else
                    stay model0

             else if edges.start then
                update ToggleHelp { model0 | yButtonState = YIdle, gamepadRepeat = Nothing }

             else if edges.lb then
                cycleTab -1 model0

             else if edges.rb then
                cycleTab 1 model0

             else
                case model0.activeTab of
                    ShareTab ->
                        if edges.b then
                            update CloseModal model0

                        else if edges.x then
                            update CopyBuildCode model0

                        else if edges.y then
                            update DownloadIo model0

                        else
                            stay model0

                    BasesTab ->
                        let
                            savedEntries =
                                List.filter (savedHere model0) (BuildHistory.entries model0.history)

                            actions =
                                List.map RestoreBuild savedEntries
                                    ++ List.map SelectHull Editor.bases

                            total =
                                List.length actions
                        in
                        if edges.b then
                            update CloseModal { model0 | gamepadRepeat = Nothing }

                        else if edges.x then
                            update PasteFromClipboard model0

                        else if edges.y then
                            update OpenQrScanner model0

                        else if edges.a then
                            case actions |> List.drop (modBy (max 1 total) model0.drawerCursor) |> List.head of
                                Just msg ->
                                    update msg model0

                                Nothing ->
                                    stay model0

                        else
                            case edgeDirection edges of
                                Just ( src, dir ) ->
                                    let
                                        ( next, cmd ) =
                                            applyDirectionStep src dir model0
                                    in
                                    ( { next | gamepadRepeat = Just { source = src, dir = dir, remaining = repeatInitialDelay } }, cmd, Stay )

                                Nothing ->
                                    stay model0

                    BuildingsTab ->
                        let
                            savedEntries =
                                List.filter (savedHere model0) (BuildHistory.entries model0.history)

                            actions =
                                List.map RestoreBuild savedEntries

                            total =
                                List.length actions
                        in
                        if edges.b then
                            update CloseModal { model0 | gamepadRepeat = Nothing }

                        else if edges.a then
                            case actions |> List.drop (modBy (max 1 total) model0.drawerCursor) |> List.head of
                                Just msg ->
                                    update msg model0

                                Nothing ->
                                    stay model0

                        else
                            case edgeDirection edges of
                                Just ( src, dir ) ->
                                    let
                                        ( next, cmd ) =
                                            applyDirectionStep src dir model0
                                    in
                                    ( { next | gamepadRepeat = Just { source = src, dir = dir, remaining = repeatInitialDelay } }, cmd, Stay )

                                Nothing ->
                                    stay model0

                    ReviewTab ->
                        if edges.b then
                            update CloseModal model0

                        else if edges.a then
                            update Finish model0

                        else
                            stay model0

                    AllBricksTab ->
                        let
                            parts =
                                allDrawerParts model0

                            total =
                                List.length parts
                        in
                        if edges.b then
                            update CloseModal { model0 | gamepadRepeat = Nothing }

                        else if edges.lt then
                            stay (jumpAllBricksCategory -1 { model0 | gamepadRepeat = Nothing })

                        else if edges.rt then
                            stay (jumpAllBricksCategory 1 { model0 | gamepadRepeat = Nothing })

                        else if edges.a then
                            case parts |> List.drop (modBy (max 1 total) model0.drawerCursor) |> List.head of
                                Just entry ->
                                    update (AddPart entry.file) { model0 | gamepadRepeat = Nothing }

                                Nothing ->
                                    stay model0

                        else
                            case edgeDirection edges of
                                Just ( src, dir ) ->
                                    let
                                        ( next, cmd ) =
                                            applyDirectionStep src dir model0
                                    in
                                    ( { next | gamepadRepeat = Just { source = src, dir = dir, remaining = repeatInitialDelay } }, cmd, Stay )

                                Nothing ->
                                    stay model0

                    BuildBricksTab ->
                        let
                            chordTurn =
                                if pad.y && Core.hasSelection model0.studio && not foundationLocked then
                                    case edgeDirection edges of
                                        Just ( _, RepeatLeft ) ->
                                            Just TurnLeft

                                        Just ( _, RepeatRight ) ->
                                            Just TurnRight

                                        Just ( _, RepeatUp ) ->
                                            Just TipForward

                                        Just ( _, RepeatDown ) ->
                                            Just TipBackward

                                        Nothing ->
                                            Nothing

                                else
                                    Nothing
                        in
                        case chordTurn of
                            Just turnDir ->
                                update (Turn turnDir) { model0 | yButtonState = YHeld { usedChord = True }, gamepadRepeat = Nothing }

                            Nothing ->
                                if edges.y then
                                    if Core.hasSelection model0.studio && not foundationLocked then
                                        stay { model0 | yButtonState = YHeld { usedChord = False }, gamepadRepeat = Nothing }

                                    else if not (Core.hasSelection model0.studio) then
                                        let
                                            ( next, cmd ) =
                                                reselectLastOrLatest model0
                                        in
                                        ( next, cmd, Stay )

                                    else
                                        stay model0

                                else if edges.back then
                                    if Core.hasSelection model0.studio then
                                        update DuplicateSelected model0

                                    else
                                        update Undo model0

                                else if edges.r3 then
                                    if Core.groupLock model0.studio /= Core.GroupLockDisabled then
                                        update (StudioMsg Core.ToggleGroupLock) model0

                                    else
                                        update FitView model0

                                else if edges.l3 then
                                    cycleStepSize model0

                                else if edges.a then
                                    update (AddPart model0.activePart) model0

                                else if edges.b then
                                    if model0.moveMode /= Nothing then
                                        update CloseMoveMode model0

                                    else if Core.hasSelection model0.studio then
                                        update (StudioMsg (Core.Select Set.empty)) model0

                                    else
                                        update Undo model0

                                else if edges.x then
                                    if Core.hasSelection model0.studio then
                                        if not onBase then
                                            update DeleteSelected model0

                                        else
                                            stay { model0 | notice = Just (lockedBaseNotice model0) }

                                    else if Core.canRedo model0.studio then
                                        update Redo model0

                                    else
                                        stay model0

                                else if edges.rt then
                                    if Core.hasSelection model0.studio && not foundationLocked then
                                        update Raise model0

                                    else
                                        stay model0

                                else if edges.lt then
                                    if Core.hasSelection model0.studio && not foundationLocked then
                                        update Lower model0

                                    else
                                        stay model0

                                else
                                    case edgeDirection edges of
                                        Just ( src, dir ) ->
                                            let
                                                ( next, cmd ) =
                                                    applyDirectionStep src dir model0
                                            in
                                            ( { next | gamepadRepeat = Just { source = src, dir = dir, remaining = repeatInitialDelay } }, cmd, Stay )

                                        Nothing ->
                                            stay model0
            )
