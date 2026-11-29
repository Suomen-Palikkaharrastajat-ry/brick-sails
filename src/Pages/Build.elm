module Pages.Build exposing
    ( BuilderTab(..)
    , Modal(..)
    , Model
    , Msg(..)
    , Outcome(..)
    , ShipCheck(..)
    , StepSize(..)
    , document
    , history
    , init
    , modalKeyDecoder
    , previewRequests
    , resize
    , setHistory
    , setLanguage
    , setShareBase
    , shipCheckFix
    , shipCheckText
    , shipChecks
    , subscriptions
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

import Browser.Events
import DesignTokens.Colors as Brand
import Dict exposing (Dict)
import FeatherIcons
import Game.BuildHistory as BuildHistory exposing (History)
import Game.ModelPreview as ModelPreview
import Game.PartLoading as PartLoading
import Game.Ports as GamePorts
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
import QRCode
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
import Svg.Attributes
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
    | ShareTab
    | ReviewTab


{-| The modal dialogs of the builder, which block the editor while open (see
`modalFrame`). The tabs not listed here are drawers that leave it usable.
-}
type Modal
    = ShareModal


{-| Editor state: the studio, the hull it stands on, whether the hull is locked,
the colour for new parts, the part pictures received so far (by
`PartCard.thumbnailKey`), the active drawer tab (`catalogOpen` and `hullsOpen`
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
    , base : Base
    , baseLocked : Bool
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
    , shareQr : Maybe ( String, QrShare.QrCode )
    , shareCopied : Bool
    , shareBase : String
    , moveMode : Maybe (Set Int)
    , stepSize : StepSize
    , lastTap : Maybe { at : Int, selection : Set Int }
    }


{-| The step of the movement mode's moves, the same control as Brick Play's
move step (`Step` in Brick Play, with its values):

  - `Stud`: 20 LDU sideways and 24 LDU (one brick) up or down. The default.
  - `HalfStud`: 10 LDU sideways and 8 LDU (one plate) up or down.
  - `Bit`: 1 LDU on every axis (`Core.setFineMove`, which body drags follow
    too while it is chosen).

-}
type StepSize
    = Stud
    | HalfStud
    | Bit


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
    | ToggleBaseLock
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
    { ldrawBase : String, ldrawFallbackBase : String, supportsPointerEvents : Bool, language : Language, width : Int, height : Int }
    -> Base
    -> Document
    -> ( Model, Cmd Msg )
init config base doc =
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
                        >> Core.setNudgeSteps builderNudgeSteps
                    )

        ( fittedStudio, fitCmd ) =
            Core.fitView studio

        model =
            { studio = fittedStudio
            , base = base
            , baseLocked = True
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
            , recentParts = initialRecentParts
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
            }

        ( sized, sizeCmd ) =
            resize config.width config.height model

        ( docked, dockCmd ) =
            requestDockParts sized
    in
    ( docked
    , Cmd.batch
        [ Cmd.map StudioMsg studioCmd
        , Cmd.map StudioMsg fitCmd
        , sizeCmd
        , dockCmd

        -- The hull pictures are asked for as soon as the hulls are known, not
        -- only when the drawer opens, so the cards are live when it does.
        , sendPreviewRequests docked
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


{-| The parts of the palette row before the player adds any: a hull brick, a
plate, a slope, a deck tile, a mast, a sail and a cannon.
-}
initialRecentParts : List String
initialRecentParts =
    [ "3001.dat", "3020.dat", "3039.dat", "3068b.dat", "3957a.dat", "2335.dat", "32828.dat" ]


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

        ToggleBaseLock ->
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
            scheduleAutoSave model (keepMoveMode model next)
    in
    if saved.activeTab /= model.activeTab || saved.catalogOpen /= model.catalogOpen || saved.hullsOpen /= model.hullsOpen then
        let
            ( resized, resizeCmd ) =
                runCore (Core.update (Core.ViewportMsg (Viewport.WindowResize saved.width (canvasHeight saved)))) saved
        in
        ( resized, Cmd.batch [ cmd, saveCmd, resizeCmd, requestPreviews resized ], outcome )

    else
        ( saved, Cmd.batch [ cmd, saveCmd ], outcome )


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
not saved.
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
            ( { next | history = saved }, Ports.saveBuildHistory (BuildHistory.toJson saved) )


{-| Save the build and start a new session, so later edits are saved as a
new entry (and the saved one stays in the history).
-}
saveSnapshot : Model -> ( Model, Cmd Msg )
saveSnapshot model =
    saveBuild model |> Tuple.mapFirst (\m -> { m | session = Nothing })


{-| The picture requests the hulls drawer still needs: every starter hull and
every saved build without a picture yet (one already known is never asked for
again). Asked for when the editor opens and again whenever the drawer opens.
-}
previewRequests : Model -> List ModelPreview.Request
previewRequests model =
    let
        hulls =
            Editor.bases
                |> List.filter (\b -> not (Dict.member (hullPreviewKey b) model.previews))
                |> List.map (\b -> ModelPreview.request (hullPreviewKey b) b.document)

        builds =
            BuildHistory.entries model.history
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
    if model.activeTab == BasesTab then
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
            in
            if Core.hasSelection model.studio && not (baseSelected model) then
                let
                    ( next, cmd ) =
                        runCore (Core.recolorSelection code) picked
                in
                ( next, Cmd.batch [ cmd, requestThumbnails next ], Stay )

            else if Core.hasSelection model.studio && baseSelected model then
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
                ( { model | notice = Just (keepBaseText model.language) }, Cmd.none, Stay )

            else
                stay (runCore Core.deleteSelection model)

        Undo ->
            stay (runCore Core.undo model)

        Redo ->
            stay (runCore Core.redo model)

        OpenMoveMode ->
            ( openMoveMode model, Cmd.none, Stay )

        TapTimed posix ->
            let
                now =
                    Time.posixToMillis posix

                selection =
                    model.studio.selection

                isSecondTap =
                    case model.lastTap of
                        Just previous ->
                            now - previous.at <= doubleTapMs && selection == previous.selection && not (Set.isEmpty selection)

                        Nothing ->
                            False
            in
            if isSecondTap then
                ( openMoveMode { model | lastTap = Nothing }, Cmd.none, Stay )

            else
                ( { model | lastTap = Just { at = now, selection = selection } }, Cmd.none, Stay )

        CloseMoveMode ->
            ( closeMoveMode model, Cmd.none, Stay )

        MoveSelected direction ->
            if model.moveMode /= Nothing && canMove model then
                stay (runCore (withoutLockedBase model (moveSelected model.stepSize direction)) model)

            else
                ( model, Cmd.none, Stay )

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
                        let
                            ( saved, saveCmd ) =
                                saveSnapshot model

                            base =
                                Editor.bases
                                    |> List.filter (\b -> b.id == entry.base)
                                    |> List.head
                                    |> Maybe.withDefault (Editor.baseOf decoded.document |> Maybe.withDefault model.base)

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
                        ( { model | history = pruned }, Ports.saveBuildHistory (BuildHistory.toJson pruned), Stay )

        RemoveBuild code ->
            let
                pruned =
                    BuildHistory.remove code model.history
            in
            ( { model | history = pruned }, Ports.saveBuildHistory (BuildHistory.toJson pruned), Stay )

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

        ToggleBaseLock ->
            if model.baseLocked then
                let
                    doc =
                        Core.getDocument model.studio

                    maybeBasePlacement =
                        Document.mainPlacements doc
                            |> List.filter (Editor.isBasePlacement model.base)
                            |> List.head
                in
                case maybeBasePlacement of
                    Just basePlacement ->
                        let
                            unlockedModel =
                                { model | baseLocked = False, notice = Nothing }

                            ( selected, selCmd ) =
                                runCore (Core.update (Core.Select (Set.singleton basePlacement.id))) unlockedModel

                            ( exploded, expCmd ) =
                                runCore (Core.update Core.ExplodeSelection) selected
                        in
                        ( { exploded | baseLocked = False, notice = Nothing }
                        , Cmd.batch [ selCmd, expCmd ]
                        , Stay
                        )

                    Nothing ->
                        ( { model | baseLocked = False, notice = Nothing }, Cmd.none, Stay )

            else
                ( { model | baseLocked = True, notice = Nothing }, Cmd.none, Stay )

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
    if model.activeTab == ShareTab then
        Just ShareModal

    else
        Nothing


{-| The key presses a modal dialog answers: Escape closes it.
-}
modalKeyDecoder : Decode.Decoder Msg
modalKeyDecoder =
    Decode.field "key" Decode.string
        |> Decode.andThen
            (\key ->
                if key == "Escape" || key == "Esc" then
                    Decode.succeed CloseModal

                else
                    Decode.fail "not Escape"
            )


{-| Replace the build with a decoded one (pasted or scanned), on the starter
hull it stands on (else the current hull). The build on the dock is saved
first, so it stays in the history.
-}
openDecoded : Ingest.DecodedShip -> Model -> ( Model, Cmd Msg )
openDecoded decoded model =
    let
        newBase =
            Editor.baseOf decoded.document |> Maybe.withDefault model.base

        ( saved, saveCmd ) =
            saveSnapshot model

        ( loaded, loadCmd ) =
            loadBuild newBase decoded.document { saved | pasteText = "", pasteError = Nothing }
    in
    ( loaded, Cmd.batch [ saveCmd, loadCmd ] )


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
shareQrOf : Model -> ( String, QrShare.QrCode )
shareQrOf model =
    let
        link =
            QrShare.shareUrl model.shareBase (Ingest.encodeShipLink (Core.getDocument model.studio))
    in
    ( link, QrShare.qrCode link )


{-| Make the shown QR code again for the build as it is now.
-}
refreshShareQr : Model -> Model
refreshShareQr model =
    case model.shareQr of
        Just _ ->
            { model | shareQr = Just (shareQrOf model) }

        Nothing ->
            model


{-| Open a drawer tab (or close it again). Opening the hulls drawer saves the
build first, so it is listed there, and later edits are saved as a new entry.
-}
openTab : BuilderTab -> Model -> ( Model, Cmd Msg )
openTab tab model =
    if tab == BasesTab && model.activeTab /= BasesTab then
        saveSnapshot model |> Tuple.mapFirst (toggleTab tab)

    else
        ( toggleTab tab model, Cmd.none )


{-| Replace the build with `doc` standing on `base` (a starter hull, a pasted
build or a saved one): the studio is reset (its undo history too), the view
fitted and the drawer closed. The hull is locked when the build still holds it
in one piece.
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
            { closed | studio = fittedStudio, base = base, baseLocked = Editor.baseIntact base doc }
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


{-| Run a studio step, unless the hull is locked and the step would split it:
then the step is dropped (its model, commands and events) and the player is
told why.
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
runCoreEvents step model =
    let
        ( studio, cmd, events ) =
            step model.studio

        isAllowed =
            not model.baseLocked
                || not (List.any (Editor.isBasePlacement model.base) (Document.mainPlacements (Core.getDocument model.studio)))
                || Editor.baseIntact model.base (Core.getDocument studio)
    in
    if isAllowed then
        ( { model | studio = studio }
        , Cmd.batch (Cmd.map StudioMsg cmd :: List.map eventCmd events)
        , events
        )

    else
        ( { model | notice = Just (keepBaseText model.language) }, Cmd.none, [] )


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


{-| The longest gap, in ms, between two taps that makes a double-tap.
-}
doubleTapMs : Int
doubleTapMs =
    400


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
    Core.selectionMovable model.studio
        && (Core.getPlacements model.studio
                |> List.any (\p -> Set.member p.id model.studio.selection && not (isLockedBase model p))
           )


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
    if canMove model then
        { model | moveMode = Just model.studio.selection }

    else
        model


{-| After an update, close the movement mode when the selection is no longer
the one it opened on, or when another drawer opened (`before` is the model
before the update).
-}
keepMoveMode : Model -> Model -> Model
keepMoveMode before after =
    case after.moveMode of
        Just opened ->
            if after.studio.selection /= opened || (after.activeTab /= before.activeTab && after.activeTab /= BuildBricksTab) then
                closeMoveMode after

            else
                after

        Nothing ->
            after


{-| Run `step` on the selection without the locked starter hull, then select
everything that was selected again, so a movement-mode move leaves the hull
where it is (the hull is one piece, so `runCore` alone would let it move).
-}
withoutLockedBase : Model -> (Core.Model -> ( Core.Model, Cmd Core.Msg, List Core.Event )) -> Core.Model -> ( Core.Model, Cmd Core.Msg, List Core.Event )
withoutLockedBase model step studio =
    let
        selection =
            studio.selection

        lockedIds =
            Core.getPlacements studio
                |> List.filter (isLockedBase model)
                |> List.map .id
                |> Set.fromList

        movable =
            Set.diff selection lockedIds
    in
    if movable == selection then
        step studio

    else
        let
            ( narrowed, cmd1, events1 ) =
                Core.update (Core.Select movable) studio

            ( moved, cmd2, events2 ) =
                step narrowed

            ( restored, cmd3, events3 ) =
                Core.update (Core.Select selection) moved
        in
        ( restored, Cmd.batch [ cmd1, cmd2, cmd3 ], events1 ++ events2 ++ events3 )


{-| The builder's own move steps (keys, Raise, Lower and the drag grid).
-}
builderNudgeSteps : { horizontal : Float, vertical : Float }
builderNudgeSteps =
    { horizontal = 20, vertical = 8 }


{-| The distances of a movement-mode step (Brick Play's `Step.steps`).
-}
stepDistances : StepSize -> { horizontal : Float, vertical : Float }
stepDistances size =
    case size of
        Stud ->
            { horizontal = 20, vertical = 24 }

        HalfStud ->
            { horizontal = 10, vertical = 8 }

        Bit ->
            { horizontal = 1, vertical = 1 }


{-| Move the selection one `size` step in `direction` (up and down as the Raise
and Lower buttons do), one history entry. The step is set only for this move,
so the builder's keys and drags keep `builderNudgeSteps`; `Bit` moves through
fine mode, which `SetStepSize` switched on.
-}
moveSelected : StepSize -> StudioShortcuts.NudgeDirection -> Core.Model -> ( Core.Model, Cmd Core.Msg, List Core.Event )
moveSelected size direction studio =
    let
        move =
            case direction of
                StudioShortcuts.Up ->
                    Core.raiseSelected

                StudioShortcuts.Down ->
                    Core.lowerSelected

                _ ->
                    Core.update (Core.NudgeSelection (StudioShortcuts.Nudge { direction = direction, fine = False }))

        ( moved, cmd, events ) =
            move (Core.setNudgeSteps (stepDistances size) studio)
    in
    ( Core.setNudgeSteps builderNudgeSteps moved, cmd, events )


{-| Whether `placement` is the locked starter hull.
-}
isLockedBase : Model -> Document.Placement -> Bool
isLockedBase model placement =
    model.baseLocked && Editor.isBasePlacement model.base placement


baseSelected : Model -> Bool
baseSelected model =
    model.baseLocked
        && (Core.getPlacements model.studio
                |> List.any (\p -> Set.member p.id model.studio.selection && Editor.isBasePlacement model.base p)
           )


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
        [ Sub.map StudioMsg (Core.subscriptions model.studio)
        , GamePorts.geometryFlattened (StudioMsg << Core.geometryFlattened)
        , GamePorts.geometryFlattenFailed (StudioMsg << Core.geometryFlattenFailed)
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
    126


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
        , Attr.style "position" "fixed"
        , Attr.style "inset" "0"
        , Attr.style "overflow" "hidden"
        , Attr.style "background" "radial-gradient(ellipse 85% 65% at 50% 18%, #1f2e3d 0%, #0d1722 55%, #050b10 100%)"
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
                    }
                    model.studio
                )
            ]
        , topBar model
        , noticeView model
        , shipChecksView model
        , bottomPanel model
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
                [ Attr.type_ "button"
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
                [ icon |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [] ]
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
            (buttonStyle True
                ++ [ onClick Finish
                   , Attr.style "background" Brand.legoYellow
                   , Attr.style "color" Brand.legoBlack
                   , Attr.style "border" "none"
                   , Attr.attribute "aria-label" (tr lang "To the shipyard" "Telakalle")
                   , Attr.title (tr lang "To the shipyard" "Telakalle")
                   ]
            )
            [ FeatherIcons.check |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml [] ]
        , div
            [ Attr.attribute "data-testid" "topbar-tabs"
            , Attr.style "display" "flex"
            , Attr.style "align-items" "center"
            , Attr.style "justify-content" "center"
            , Attr.style "gap" "4px"
            , Attr.style "flex" "1"
            , Attr.style "min-width" "0"
            , Attr.style "overflow-x" "auto"
            ]
            [ tabBtn BasesTab "data-hulls-toggle" (tr lang "Starter hulls" "Aloitusrungot") FeatherIcons.anchor
            , tabBtn ShareTab "data-share-toggle" (T.shareTab lang) FeatherIcons.share2
            , tabBtn ReviewTab "data-review-toggle" (tr lang "Evaluation" "Arviointi") FeatherIcons.award
            ]
        , div [ Attr.style "margin-left" "auto", Attr.style "display" "flex", Attr.style "align-items" "center", Attr.style "gap" "4px" ]
            [ iconButton (tr lang "Show the whole ship" "Näytä koko laiva") FeatherIcons.maximize (Just FitView)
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


{-| The lock controls at the far right of the palette row (matching Brick
Racer): the grouping lock, then the hull lock.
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
        , lockButton model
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
        [ icon
            |> FeatherIcons.withSize 18
            |> FeatherIcons.toHtml []
        ]


{-| Hull lock toggle: locks the starter hull so edits cannot split it. A shield
with a small "Hull" caption, so it is not mistaken for the grouping lock.
-}
lockButton : Model -> Html Msg
lockButton model =
    let
        lang =
            model.language

        locked =
            model.baseLocked

        label =
            if locked then
                T.hullLockedLabel lang

            else
                T.hullUnlockedLabel lang
    in
    button
        [ Attr.type_ "button"
        , onClick ToggleBaseLock
        , Attr.attribute "data-testid" "base-lock"
        , Attr.attribute "aria-pressed"
            (if locked then
                "true"

             else
                "false"
            )
        , Attr.style "display" "inline-flex"
        , Attr.style "flex-direction" "column"
        , Attr.style "gap" "1px"
        , Attr.style "padding" "0"
        , Attr.style "touch-action" "manipulation"
        , Attr.style "align-items" "center"
        , Attr.style "justify-content" "center"
        , Attr.style "width" "40px"
        , Attr.style "height" "40px"
        , Attr.style "flex-shrink" "0"
        , Attr.style "border-radius" "12px"
        , Attr.style "border"
            (if locked then
                "1px solid rgba(255, 255, 255, 0.2)"

             else
                "1px solid #f59e0b"
            )
        , Attr.style "background"
            (if locked then
                "rgba(15, 23, 42, 0.82)"

             else
                "rgba(245, 158, 11, 0.25)"
            )
        , Attr.style "color"
            (if locked then
                "#cbd5e1"

             else
                "#fbbf24"
            )
        , Attr.style "cursor" "pointer"
        , Attr.style "pointer-events" "auto"
        , Attr.title label
        , Attr.attribute "aria-label" label
        ]
        [ (if locked then
            FeatherIcons.shield

           else
            FeatherIcons.shieldOff
          )
            |> FeatherIcons.withSize 16
            |> FeatherIcons.toHtml []
        , span
            [ Attr.style "font-size" "9px"
            , Attr.style "line-height" "1"
            , Attr.style "font-weight" "600"
            , Attr.attribute "aria-hidden" "true"
            ]
            [ text (T.hullLockCaption lang) ]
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
        [ toolButton (tr lang "Undo" "Kumoa") FeatherIcons.cornerUpLeft (enabledIf (Core.canUndo model.studio) Undo)
        , toolButton (tr lang "Redo" "Tee uudelleen") FeatherIcons.cornerUpRight (enabledIf (Core.canRedo model.studio) Redo)
        , toolButton (tr lang "Turn left" "Käännä vasemmalle") FeatherIcons.rotateCcw (enabledIf hasSelection (Turn TurnLeft))
        , toolButton (tr lang "Turn right" "Käännä oikealle") FeatherIcons.rotateCw (enabledIf hasSelection (Turn TurnRight))
        , toolButton (tr lang "Raise" "Nosta") FeatherIcons.arrowUp (enabledIf hasSelection Raise)
        , toolButton (tr lang "Lower" "Laske") FeatherIcons.arrowDown (enabledIf hasSelection Lower)
        , if wide then
            toolButton (tr lang "Copy" "Kopioi") FeatherIcons.copy (enabledIf (hasSelection && not onBase) CopySelected)

          else
            text ""
        , if wide then
            toolButton (tr lang "Paste" "Liitä") FeatherIcons.clipboard (Just PasteSelected)

          else
            text ""
        , toolButton
            (if onBase then
                tr lang "The hull cannot be deleted" "Runkoa ei voi poistaa"

             else
                tr lang "Delete" "Poista"
            )
            FeatherIcons.trash2
            (enabledIf (hasSelection && not onBase) DeleteSelected)
        ]


{-| The toolbar above the palette while the movement mode is open: undo and
redo, the six moves (left, right, away, toward, up, down), the step control and
Done. The row scrolls sideways on narrow screens, and below 640 px wide the undo and
redo buttons are left out.
-}
movementControls : Model -> Html Msg
movementControls model =
    let
        lang =
            model.language

        movable =
            canMove model

        move direction label icon =
            toolButton label icon (enabledIf movable (MoveSelected direction))
    in
    div
        [ Attr.attribute "data-testid" "movement-toolbar"
        , Attr.attribute "role" "toolbar"
        , Attr.attribute "aria-label" (tr lang "Movement tools" "Siirtotyökalut")
        , Attr.style "display" "flex"
        , Attr.style "align-items" "center"
        , Attr.style "justify-content" "safe center"
        , Attr.style "gap" "6px"
        , Attr.style "flex-shrink" "0"
        , Attr.style "overflow-x" "auto"
        ]
        [ if model.width >= 640 then
            toolButton (tr lang "Undo" "Kumoa") FeatherIcons.cornerUpLeft (enabledIf (Core.canUndo model.studio) Undo)

          else
            text ""
        , if model.width >= 640 then
            toolButton (tr lang "Redo" "Tee uudelleen") FeatherIcons.cornerUpRight (enabledIf (Core.canRedo model.studio) Redo)

          else
            text ""
        , move StudioShortcuts.Left (tr lang "Move left" "Siirrä vasemmalle") FeatherIcons.chevronLeft
        , move StudioShortcuts.Right (tr lang "Move right" "Siirrä oikealle") FeatherIcons.chevronRight
        , move StudioShortcuts.Away (tr lang "Move away" "Siirrä loitommas") FeatherIcons.chevronUp
        , move StudioShortcuts.Toward (tr lang "Move toward" "Siirrä lähemmäs") FeatherIcons.chevronDown
        , move StudioShortcuts.Up (tr lang "Move up" "Siirrä ylös") FeatherIcons.arrowUp
        , move StudioShortcuts.Down (tr lang "Move down" "Siirrä alas") FeatherIcons.arrowDown
        , stepToggle model
        , toolButton (tr lang "Done" "Valmis") FeatherIcons.check (Just CloseMoveMode)
        ]


{-| The movement step control: one stud, half a stud or a bit, the choices
Brick Play's ring offers. The chosen step is pressed.
-}
stepToggle : Model -> Html Msg
stepToggle model =
    div
        [ Attr.attribute "role" "group"
        , Attr.attribute "aria-label" (tr model.language "Move step" "Siirtoaskel")
        , Attr.style "display" "flex"
        , Attr.style "flex-shrink" "0"
        , Attr.style "border-radius" "10px"
        , Attr.style "overflow" "hidden"
        , Attr.style "border" "1px solid rgba(255, 255, 255, 0.25)"
        ]
        (List.map (stepButton model.language model.stepSize) [ Stud, HalfStud, Bit ])


{-| One segment of the step control.
-}
stepButton : Language -> StepSize -> StepSize -> Html Msg
stepButton lang current size =
    let
        selected =
            current == size
    in
    button
        [ Attr.type_ "button"
        , Attr.attribute "aria-label" (stepName lang size)
        , Attr.attribute "aria-pressed"
            (if selected then
                "true"

             else
                "false"
            )
        , Attr.title (stepTip lang size)
        , onClick (SetStepSize size)
        , Attr.style "width" "44px"
        , Attr.style "height" "44px"
        , Attr.style "border" "none"
        , Attr.style "background"
            (if selected then
                "rgba(250, 200, 10, 0.35)"

             else
                "rgba(30, 41, 59, 0.85)"
            )
        , Attr.style "color" "#f8fafc"
        , Attr.style "font-size" "15px"
        , Attr.style "font-weight" "600"
        , Attr.style "cursor" "pointer"
        , Attr.style "touch-action" "manipulation"
        ]
        [ text (stepLabel lang size) ]


{-| The step's label on its segment of the step control: `1`, `½`, or the
bit's name in the language.
-}
stepLabel : Language -> StepSize -> String
stepLabel lang size =
    case size of
        Stud ->
            "1"

        HalfStud ->
            "½"

        Bit ->
            tr lang "Bit" "Pikku"


stepName : Language -> StepSize -> String
stepName lang size =
    case size of
        Stud ->
            I18n.ringStudStep lang

        HalfStud ->
            I18n.ringHalfStudStep lang

        Bit ->
            I18n.ringBitStep lang


stepTip : Language -> StepSize -> String
stepTip lang size =
    case size of
        Stud ->
            I18n.ringStudStepTip lang

        HalfStud ->
            I18n.ringHalfStudStepTip lang

        Bit ->
            I18n.ringBitStepTip lang


{-| A 44 px touch target of the modelling toolbar.
-}
toolButton : String -> FeatherIcons.Icon -> Maybe Msg -> Html Msg
toolButton label icon maybeMsg =
    let
        enabled =
            maybeMsg /= Nothing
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
        [ icon |> FeatherIcons.withSize 16 |> FeatherIcons.toHtml [] ]


colourRow : Model -> Html Msg
colourRow model =
    div
        [ Attr.attribute "role" "listbox"
        , Attr.attribute "aria-label" (tr model.language "Colour" "Väri")
        , Attr.attribute "data-testid" "color-palette"
        , Attr.style "display" "grid"
        , Attr.style "grid-template-columns" "repeat(4, 26px)"
        , Attr.style "grid-template-rows" "repeat(2, 26px)"
        , Attr.style "gap" "4px"
        , Attr.style "flex-shrink" "0"
        ]
        (List.map (swatchView model) Editor.palette)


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
            , Attr.style "scrollbar-width" "thin"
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

        section category =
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
                    (List.map (catalogCard model) (matching category))
                ]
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
                (Editor.partCategories
                    |> List.filter (\category -> not (List.isEmpty (matching category)))
                    |> List.map section
                )
            ]
        ]


{-| A part of the full catalog: its picture on the palette cards' light tile,
its name and its number.
-}
catalogCard : Model -> PartEntry -> Html Msg
catalogCard model entry =
    let
        name =
            tr model.language entry.nameEn entry.nameFi

        number =
            String.replace ".dat" "" entry.file
    in
    button
        [ Attr.type_ "button"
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

        renderBaseCard base =
            let
                isCurrent =
                    base.id == model.base.id

                name =
                    baseName lang base
            in
            button
                [ Attr.type_ "button"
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
                (List.map renderBaseCard Editor.bases)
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


{-| The saved builds (`Game.BuildHistory`), newest first, as cards like the
hull cards: a picture of the build, its hull, part count and age. A tap opens
the build again; the build open now is marked.
-}
historyCards : Model -> Html Msg
historyCards model =
    let
        lang =
            model.language

        card entry =
            let
                hullName =
                    Editor.bases
                        |> List.filter (\b -> b.id == entry.base)
                        |> List.head
                        |> Maybe.map (baseName lang)
                        |> Maybe.withDefault (tr lang "Ship" "Laiva")

                isCurrent =
                    entry.code == model.savedCode
            in
            div [ Attr.style "position" "relative" ]
                [ button
                    [ Attr.type_ "button"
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
    case BuildHistory.entries model.history of
        [] ->
            div [ Attr.attribute "data-testid" "build-history-empty", Attr.style "font-size" "12px", Attr.style "color" "#94a3b8" ]
                [ text (T.buildHistoryEmpty lang) ]

        saved ->
            div (Attr.attribute "data-testid" "build-history" :: cardGridStyle)
                (List.map card saved)


{-| The share dialog (`ShareTab`, a modal): the build's link in a read-only
field to copy (the same link the QR code holds and `CopyBuildCode` copies), a
BrickLink Studio `.io` download (`DownloadIo`), and the QR code, shown from
the start.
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
    modalFrame
        { testId = "share-dialog"
        , title = T.shareDialogTitle lang
        , closeLabel = T.closeDialog lang
        , onClose = CloseModal
        }
        [ div [ Attr.style "display" "flex", Attr.style "flex-wrap" "wrap", Attr.style "gap" "16px", Attr.style "align-items" "flex-start", Attr.style "justify-content" "center" ]
            [ div [ Attr.style "display" "flex", Attr.style "flex-direction" "column", Attr.style "gap" "8px", Attr.style "flex" "1 1 240px", Attr.style "min-width" "0" ]
                [ sectionLabel (T.shareCodeLabel lang)
                , div [ Attr.style "display" "flex", Attr.style "gap" "6px", Attr.style "align-items" "stretch" ]
                    [ textarea
                        [ Attr.attribute "data-testid" "share-code"
                        , Attr.readonly True
                        , Attr.rows 3
                        , Attr.value link
                        , Attr.attribute "aria-label" (T.shareCodeLabel lang)
                        , Attr.attribute "spellcheck" "false"
                        , Attr.style "flex" "1"
                        , Attr.style "min-width" "0"
                        , Attr.style "box-sizing" "border-box"
                        , Attr.style "padding" "8px"
                        , Attr.style "border-radius" "8px"
                        , Attr.style "background" "rgba(15, 23, 42, 0.8)"
                        , Attr.style "border" "1px solid rgba(148, 163, 184, 0.3)"
                        , Attr.style "color" Brand.legoWhite
                        , Attr.style "font-family" "monospace"
                        , Attr.style "font-size" "12px"
                        , Attr.style "line-height" "1.4"
                        , Attr.style "word-break" "break-all"
                        , Attr.style "resize" "none"
                        , Attr.style "user-select" "text"
                        , Attr.style "-webkit-user-select" "text"
                        ]
                        []
                    , button
                        [ Attr.type_ "button"
                        , onClick CopyBuildCode
                        , Attr.attribute "data-testid" "share-copy-icon"
                        , Attr.attribute "aria-label" (T.copyShareLink lang)
                        , Attr.title (T.copyShareLink lang)
                        , Attr.style "width" "40px"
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
                        [ FeatherIcons.copy |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [] ]
                    ]
                , div [ Attr.style "display" "flex", Attr.style "flex-wrap" "wrap", Attr.style "align-items" "center", Attr.style "gap" "8px" ]
                    [ button
                        (Attr.attribute "data-testid" "share-copy" :: onClick CopyBuildCode :: secondaryButtonStyle)
                        [ text (T.copyButton lang) ]
                    , if model.shareCopied then
                        span [ Attr.attribute "data-testid" "share-copied", Attr.attribute "role" "status", Attr.style "font-size" "12px", Attr.style "color" "#86efac" ]
                            [ text (T.shareCopied lang) ]

                      else
                        text ""
                    ]
                , button
                    (Attr.attribute "data-testid" "share-download-io"
                        :: onClick DownloadIo
                        :: Attr.style "display" "inline-flex"
                        :: Attr.style "align-items" "center"
                        :: Attr.style "gap" "6px"
                        :: Attr.style "align-self" "flex-start"
                        :: secondaryButtonStyle
                    )
                    [ FeatherIcons.download |> FeatherIcons.withSize 16 |> FeatherIcons.toHtml []
                    , span [] [ text (T.shareDownloadIo lang) ]
                    ]
                ]
            , shareQrView model code
            ]
        ]


{-| The frame of every modal dialog of the builder: a translucent shade over
the whole editor that takes every tap outside the dialog (a tap on it closes
the dialog), and the dialog with its title and a close (X) button at the top
right. The Escape key is subscribed to separately (`modalKeyDecoder`).
-}
modalFrame : { testId : String, title : String, closeLabel : String, onClose : msg } -> List (Html msg) -> Html msg
modalFrame config body =
    div
        [ Attr.attribute "data-testid" "modal-layer"
        , Attr.style "position" "fixed"
        , Attr.style "inset" "0"
        , Attr.style "z-index" "60"
        , Attr.style "display" "flex"
        , Attr.style "align-items" "center"
        , Attr.style "justify-content" "center"
        , Attr.style "box-sizing" "border-box"
        , Attr.style "padding" "max(12px, env(safe-area-inset-top)) max(12px, env(safe-area-inset-right)) max(12px, env(safe-area-inset-bottom)) max(12px, env(safe-area-inset-left))"
        ]
        [ div
            [ Attr.attribute "data-testid" "modal-backdrop"
            , Attr.attribute "aria-hidden" "true"
            , onClick config.onClose
            , Attr.style "position" "absolute"
            , Attr.style "inset" "0"
            , Attr.style "background" "rgba(2, 6, 23, 0.66)"
            , Attr.style "backdrop-filter" "blur(2px)"
            , Attr.style "-webkit-backdrop-filter" "blur(2px)"
            , Attr.style "touch-action" "none"
            ]
            []
        , div
            [ Attr.attribute "data-testid" config.testId
            , Attr.attribute "role" "dialog"
            , Attr.attribute "aria-modal" "true"
            , Attr.attribute "aria-label" config.title
            , Attr.style "position" "relative"
            , Attr.style "width" "100%"
            , Attr.style "max-width" "680px"
            , Attr.style "max-height" "100%"
            , Attr.style "overflow-y" "auto"
            , Attr.style "box-sizing" "border-box"
            , Attr.style "padding" "12px 16px 16px"
            , Attr.style "border-radius" "16px"
            , Attr.style "background" "rgba(5, 19, 29, 0.98)"
            , Attr.style "border" "1px solid rgba(255, 255, 255, 0.15)"
            , Attr.style "box-shadow" "0 20px 48px rgba(0, 0, 0, 0.55)"
            , Attr.style "color" "#f8fafc"
            ]
            [ div [ Attr.style "display" "flex", Attr.style "align-items" "center", Attr.style "justify-content" "space-between", Attr.style "gap" "8px", Attr.style "margin-bottom" "12px" ]
                [ h3 [ Attr.style "font-size" "14px", Attr.style "font-weight" "800", Attr.style "color" Brand.legoYellow, Attr.style "text-transform" "uppercase", Attr.style "margin" "0" ]
                    [ text config.title ]
                , button
                    [ Attr.type_ "button"
                    , onClick config.onClose
                    , Attr.attribute "data-testid" "modal-close"
                    , Attr.attribute "aria-label" config.closeLabel
                    , Attr.title config.closeLabel
                    , Attr.style "width" "36px"
                    , Attr.style "height" "36px"
                    , Attr.style "flex-shrink" "0"
                    , Attr.style "border-radius" "50%"
                    , Attr.style "border" "1px solid rgba(148, 163, 184, 0.4)"
                    , Attr.style "background" "rgba(15, 23, 42, 0.85)"
                    , Attr.style "color" Brand.legoWhite
                    , Attr.style "cursor" "pointer"
                    , Attr.style "display" "flex"
                    , Attr.style "align-items" "center"
                    , Attr.style "justify-content" "center"
                    , Attr.style "touch-action" "manipulation"
                    ]
                    [ FeatherIcons.x |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [] ]
                ]
            , div [] body
            ]
        ]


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


{-| The build's QR code with its caption, or, for a build too big for a QR
code, a note to copy the link instead. The code is as big as fits the share
dialog, at most 320 px, on white with a quiet zone (`QRCode.toSvg`).
-}
shareQrView : Model -> QrShare.QrCode -> Html Msg
shareQrView model code =
    case code of
        QrShare.QrReady qr ->
            let
                size =
                    clamp 120 320 (min (model.width - 72) (model.height - 140))
            in
            div
                [ Attr.attribute "data-testid" "share-qr"
                , Attr.style "display" "flex"
                , Attr.style "flex-direction" "column"
                , Attr.style "align-items" "center"
                , Attr.style "gap" "6px"
                , Attr.style "max-width" "100%"
                ]
                [ div
                    [ Attr.attribute "data-testid" "share-qr-code"
                    , Attr.style "width" (px size)
                    , Attr.style "max-width" "100%"
                    , Attr.style "aspect-ratio" "1 / 1"
                    , Attr.style "box-sizing" "border-box"
                    , Attr.style "padding" "6px"
                    , Attr.style "border-radius" "8px"
                    , Attr.style "background" "#ffffff"
                    ]
                    [ QRCode.toSvg [ Svg.Attributes.width "100%", Svg.Attributes.height "100%" ] qr ]
                , div
                    [ Attr.attribute "data-testid" "share-qr-caption"
                    , Attr.style "font-size" "12px"
                    , Attr.style "color" "#cbd5e1"
                    , Attr.style "text-align" "center"
                    ]
                    [ text (T.qrShareCaption model.language) ]
                ]

        QrShare.TooLong length ->
            div
                [ Attr.attribute "data-testid" "share-qr-too-large"
                , Attr.attribute "role" "status"
                , Attr.style "font-size" "12px"
                , Attr.style "color" "#fbbf24"
                ]
                [ text (T.qrTooLarge model.language length QrShare.maxQrLength) ]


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


secondaryButtonStyle : List (Html.Attribute Msg)
secondaryButtonStyle =
    [ Attr.type_ "button"
    , Attr.style "padding" "6px 12px"
    , Attr.style "max-width" "100%"
    , Attr.style "border-radius" "8px"
    , Attr.style "background" "rgba(15, 23, 42, 0.8)"
    , Attr.style "color" Brand.legoWhite
    , Attr.style "font-weight" "700"
    , Attr.style "font-size" "12px"
    , Attr.style "cursor" "pointer"
    , Attr.style "border" "1px solid rgba(148, 163, 184, 0.3)"
    , Attr.style "touch-action" "manipulation"
    ]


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


iconButton : String -> FeatherIcons.Icon -> Maybe Msg -> Html Msg
iconButton label icon maybeMsg =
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
        [ icon |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [] ]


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


keepBaseText : Language -> String
keepBaseText lang =
    tr lang "The hull stays in one piece." "Runko pysyy yhtenä kappaleena."


keepBaseColours : Language -> String
keepBaseColours lang =
    tr lang "The hull keeps its colours. Pick a part you added to colour it." "Runko pitää värinsä. Valitse lisäämäsi osa värittääksesi sen."


tr : Language -> String -> String -> String
tr lang en fi =
    case lang of
        Fi ->
            fi

        En ->
            en
