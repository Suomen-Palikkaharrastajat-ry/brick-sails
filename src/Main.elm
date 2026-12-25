module Main exposing (Flags, Model, Msg(..), init, main, update, view)

{-| Top-level Elm Architecture entry point for Brick Sails (`brick-sails`).
Deployed to <https://ohoi.palikkaharrastajat.fi>.

Two screens: the boat picker (`Pages.Shipyard`) and the race (`Pages.Sail`).

The interface is in Finnish unless the `language` flag (a `?lang=` link or a
saved choice, read by the shared boot code) asks for English. The FI / EN
switch on the boat picker changes it and saves the choice.

Every boat is a brick model. `Main` owns the part cache: it parses each boat's
LDraw document once, fetches the parts it needs from the catalog
(`LDraw.Resolve`, one pre-bundled MPD per part), and builds each boat's
geometry once all of its parts are in (`Sails.ShipMesh`). The meshes are kept
in `meshes` by boat name and handed to the views.

A ship built in the brick building apps can be loaded from a build link in
the page URL, a pasted link or an opened model file (`Sails.Ingest`). It
appears as an extra "Your ship" entry in the boat picker.

A ship can also be built here, in the ship editor (`Pages.Build`, open while
`builder` is set): the player picks one of the starter hulls and builds on
it. "Use ship" loads the build exactly like a build link, as "Your ship", and
puts its link in the URL; "Edit ship" opens a ship standing on a starter hull
again.

The editor saves the build as it goes into the build history
(`Game.BuildHistory`, in localStorage through `Ports.saveBuildHistory`; the
saved history arrives through `Ports.buildHistoryLoaded` at start-up). So a
reload, or a phone discarding the hidden tab, does not lose the build: the
shipyard's editor button opens the newest saved build (`draft`) — unless the
page was opened on a ship link that is not one of the saved builds, which it
then edits — and the editor's hulls drawer lists all the saved builds.

Ships are kept there. A building (`Pages.Build` in plot mode) has its own history
(`plotHistory`, through `Ports.savePlotHistory`), listed in the building editor's
saved buildings drawer; any building entry an older version saved in the ships'
history is moved to it at start-up (`BuildHistoryLoaded`, then `PlotHistoryLoaded`).

A build moves to another device by QR code: the editor shows the build link
as a QR code, and its scan button opens the camera of the shared runtime
(`GamePorts.openQrScanner`). The scanned text comes back here through
`GamePorts.qrCodeScanned` and goes to the open editor (`Build.ScannedCode`).
The shipyard's room field has the same camera button (`ScanRoomCode`): with
no editor open, a scanned room link or bare room code fills the field
(`Sails.Room.scannedRoomCode`), and the player joins with the join button.

The room field is emptied whenever the player comes back to the shipyard
from a voyage (`ReturnToShipyard`), so an old room code is not left to join
by mistake. It starts empty: a room link opened from outside
(`#room=CODE`) is joined straight away by the shared runtime, not through the
field. `init`, `update` and the messages are exposed for the tests.

In a multiplayer room every player shares their ship once: a built-in boat by
name, a loaded build as a `#b/...` build link. Room updates only name it by
`vehicleId`; the JS runtime fetches each ship once and hands it over through
`GamePorts.multiplayerVehicleLoaded`. A shared build goes through the same checks
and geometry pipeline as "Your ship" and is kept in `documents` and `meshes`
under `remoteKey id`, so it is built once per id.

Play in a room is cooperative: the players are one crew on one course, and
the room's result is the crew's shared time (`Sails.Crew`, `Pages.Sail`), so
only solo runs go to the local leaderboard.

-}

import Browser
import Browser.Dom as Dom
import Browser.Events
import Dict exposing (Dict)
import Game.BrickProps as BrickProps
import Game.BuildHistory as BuildHistory exposing (History)
import Game.Gamepad as Gamepad
import Game.GraphicsLoss as GraphicsLoss
import Game.MapParams as MapParams exposing (Biome, MapParams, Pick(..), Season, Selection, WeatherKind)
import Game.Multiplayer as Multiplayer
import Game.PartLoading as PartLoading
import Game.Ports as GamePorts
import Game.Quality exposing (QualityMode(..), QualityTier(..))
import Html exposing (Html, div)
import Html.Attributes as Attr
import Http
import I18n exposing (Language(..))
import Json.Decode as Decode
import LDraw.Document as Document exposing (Document)
import LDraw.Parser as Parser
import LDraw.Resolve as Resolve exposing (PartCache, ResolverConfig)
import LDraw.Writer as Writer
import Pages.Build as Build
import Pages.Sail as Sail
import Pages.Shipyard as Shipyard
import Ports
import Render.Camera exposing (Camera)
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.Chart as Chart
import Sails.Difficulty as Difficulty exposing (Difficulty)
import Sails.Editor as Editor
import Sails.Handling as Handling
import Sails.Hull as Hull
import Sails.I18n as SailsI18n
import Sails.Ingest as Ingest
import Sails.LandParty as LandParty exposing (Party(..))
import Sails.NpcShips as NpcShips
import Sails.QrShare as QrShare
import Sails.Quality as Quality
import Sails.Render as Render
import Sails.Room as SailsRoom
import Sails.SavedGame as SavedGame exposing (SavedGame)
import Sails.Scenery as Scenery
import Sails.ShipMesh as ShipMesh exposing (ShipMesh)
import Sails.Toast as Toast
import Sails.Types exposing (Boat, BoatKind(..), Course, ViewMode(..))
import Sails.VoyageSnapshot as VoyageSnapshot exposing (VoyageSnapshot)
import Sails.World as World
import Task
import WebGL


type alias Flags =
    { savedAudioMuted : Bool
    , savedLeaderboardJson : String
    , ldrawBase : String
    , ldrawFallbackBase : String
    , initialHash : String
    , predecodedInitialBytes : Maybe (List Int)
    , language : String
    , supportsPointerEvents : Bool
    , baseUrl : String
    , reducedMotion : Bool
    }


{-| What we know about a ship another player shared, by vehicle id.
-}
type RemoteShip
    = RemoteBoat String
    | RemoteBuild
    | RemoteUnusable


type alias Model =
    { resolver : ResolverConfig
    , partCache : PartCache
    , documents : Dict String Document
    , meshes : Dict String ShipMesh
    , props : Render.Props
    , customShip : Maybe Boat
    , remoteShips : Dict String RemoteShip
    , loadError : Maybe String
    , boat : Boat
    , selection : Selection
    , -- How hostile the sea is (`Sails.Difficulty`): the menu's fourth world
      -- button, kept for every voyage of the session and saved in the
      -- browser (`Ports.saveDifficulty`). Not part of the map code.
      difficulty : Difficulty
    , seedText : String
    , seedEditing : Bool
    , course : Course
    , chart : Chart.Chart
    , viewMode : ViewMode
    , sailModel : Maybe Sail.SailModel
    , audioMuted : Bool
    , musicMuted : Bool
    , tilt : { available : Bool, enabled : Bool }
    , gamepad : Gamepad.Pad
    , gamepad2 : Gamepad.Pad
    , playMode : Shipyard.PlayMode
    , activeSlot : Shipyard.PlayerSlot
    , playerTwoBoat : Maybe Boat
    , fourthFraming : Bool
    , pvpShooting : Bool
    , dynamicSplit : Bool
    , unsinkableHull : Bool
    , freeBuilding : Bool
    , isFullscreen : Bool
    , shipyardFocus : Shipyard.ShipyardFocus
    , shipyardTime : Float
    , shipyardMotionPaused : Bool
    , shipyardHelpOpen : Bool
    , viewportWidth : Int
    , viewportHeight : Int
    , roomCodeInput : String
    , language : Language
    , ldrawBase : String
    , ldrawFallbackBase : String
    , supportsPointerEvents : Bool
    , baseUrl : String
    , builder : Maybe Build.Model
    , plotBuilder1 : Maybe Build.Model
    , plotBuilder2 : Maybe Build.Model
    , flattenQueue : List Int
    , buildHistory : History
    , plotHistory : History
    , legacyBuildings : List BuildHistory.Entry
    , linkedShip : Maybe String
    , draft : Maybe ( Editor.Base, Document )
    , awaitingLastBuild : Bool
    , safeMode : Bool
    , qualityMode : QualityMode
    , quality : Maybe QualityTier
    , -- The voyage snapshot the browser kept before a crash (`main.js`). It is
      -- not resumed by itself: the next start of the same course resumes it
      -- (`StartSailing`), and then it is dropped.
      pendingSnapshot : Maybe VoyageSnapshot
    , -- The voyage time of the last saved snapshot (`Nothing`: the next
      -- chance saves one). Saves come every `voyageSaveInterval` seconds.
      voyageSavedAt : Maybe Float
    , savedGame : Maybe SavedGame
    , -- The connection of a resilient room (`GamePorts.multiplayerConnectionChanged`),
      -- kept here too so a voyage opened after it arrives starts with it.
      connection : Multiplayer.Connection
    }


type Msg
    = StartSailing
    | StartHostMultiplayer Multiplayer.SessionMode
    | JoinMultiplayer String
    | RoomCodeChanged String
    | MultiplayerRoomChanged Decode.Value
    | MultiplayerConnectionChanged Decode.Value
    | MultiplayerError String
    | MultiplayerVehicleLoaded { id : String, payload : String }
    | ReturnToShipyard
    | SavedGameLoaded String
    | ContinueSavedGame
    | DeleteSavedGame
    | ToggleMute
    | ToggleMusic
    | MusicMutedLoaded Bool
    | TiltStatusChanged { available : Bool, enabled : Bool }
    | GamepadUpdated Gamepad.State
    | ShipyardTick Float
    | BuildTick Float
    | ToggleShipyardMotion
    | ToggleShipyardHelp
    | SetPlayMode Shipyard.PlayMode
    | SelectPlayerSlot Shipyard.PlayerSlot
    | ToggleFourthFraming
    | TogglePvpShooting
    | ToggleDynamicSplit
    | ToggleUnsinkableHull
    | ToggleFreeBuilding
    | ToggleFullscreen
    | FullscreenChanged Bool
    | ViewportResized { width : Int, height : Int }
    | SailMessage Sail.SailMsg
    | PartFetched String (Result Http.Error String)
    | HashChanged String
    | QrCodeScanned String
    | QrScannerError String
    | ScanRoomCode
    | StartBuild String
    | EditShip
    | BuildMsg Build.Msg
    | PlotBuildMsg1 Build.Msg
    | PlotBuildMsg2 Build.Msg
    | PlotGeometryFlattened String
    | PlotGeometryFlattenFailed String
    | PickBiome (Pick Biome)
    | PickSeason (Pick Season)
    | PickWeather (Pick WeatherKind)
    | PickDifficulty Difficulty
    | DifficultyLoaded String
    | EditSeed
    | SeedTyped String
    | CommitSeed
    | CopyMapLink
    | BuildHistoryLoaded String
    | PlotHistoryLoaded String
    | SafeModeChanged Bool
    | QualityLoaded String
    | QualityModeLoaded String
    | CycleQualityMode
    | QualityStepDown String
    | VoyageSnapshotFound String
    | NoOp


main : Program Flags Model Msg
main =
    Browser.element
        { init = init
        , view = view
        , update = updateMarkingVoyage
        , subscriptions = subscriptions
        }


init : Flags -> ( Model, Cmd Msg )
init flags =
    let
        -- A link's map, else every pick left to chance with seed 1.
        selection =
            case Ingest.mapFromHash flags.initialHash of
                Just linked ->
                    exactSelection linked

                Nothing ->
                    MapParams.anySelection

        initialCourse =
            courseOf selection

        base =
            { resolver = PartLoading.resolverFromFlags flags
            , partCache = Resolve.initCache
            , documents =
                (Boats.all |> List.map (\b -> ( b.name, Document.parse b.ldraw )))
                    ++ (NpcShips.all |> List.map (\( name, ldraw ) -> ( name, Document.parse ldraw )))
                    ++ (Scenery.all |> List.map (\piece -> ( Scenery.key piece, Document.parse piece.ldraw )))
                    |> Dict.fromList
            , meshes = Dict.empty
            , props = Dict.empty
            , customShip = Nothing
            , remoteShips = Dict.empty
            , loadError = Nothing
            , boat = Boats.default
            , selection = selection
            , difficulty = Difficulty.default
            , seedText = MapParams.toCode (MapParams.resolve selection)
            , seedEditing = False
            , course = initialCourse
            , chart = Chart.fromMap initialCourse.map
            , viewMode = ViewShipyard
            , sailModel = Nothing
            , audioMuted = flags.savedAudioMuted
            , musicMuted = False
            , tilt = { available = False, enabled = False }
            , gamepad = Gamepad.init
            , gamepad2 = Gamepad.init
            , playMode = Shipyard.SoloPlay
            , activeSlot = Shipyard.SlotPlayer1
            , playerTwoBoat = Nothing
            , fourthFraming = False
            , pvpShooting = True
            , dynamicSplit = True
            , unsinkableHull = False
            , freeBuilding = False
            , isFullscreen = False
            , shipyardFocus = Shipyard.FocusSail
            , shipyardTime = 0
            , shipyardMotionPaused = flags.reducedMotion
            , shipyardHelpOpen = False
            , viewportWidth = 1024
            , viewportHeight = 768
            , roomCodeInput = ""
            , language = SailsI18n.fromFlag flags.language
            , ldrawBase = flags.ldrawBase
            , ldrawFallbackBase = flags.ldrawFallbackBase
            , baseUrl = flags.baseUrl
            , supportsPointerEvents = flags.supportsPointerEvents
            , builder = Nothing
            , plotBuilder1 = Nothing
            , plotBuilder2 = Nothing
            , flattenQueue = []
            , buildHistory = BuildHistory.empty
            , plotHistory = BuildHistory.empty
            , legacyBuildings = []
            , linkedShip = Nothing
            , draft = Nothing

            -- A room link or direct builder link is not waiting for the last build.
            , awaitingLastBuild = not hasPayload && not isBuild && not (String.contains "room=" flags.initialHash)
            , safeMode = False
            , qualityMode = Auto
            , quality = Nothing
            , pendingSnapshot = Nothing
            , voyageSavedAt = Nothing
            , savedGame = Nothing
            , connection = Multiplayer.emptyConnection
            }

        isBuild =
            Ingest.isBuildRoute flags.initialHash

        hasPayload =
            flags.predecodedInitialBytes /= Nothing || Ingest.hasShipPayload flags.initialHash

        ( loadedModel, loadedCmd ) =
            if hasPayload then
                loadShip flags.predecodedInitialBytes flags.initialHash base

            else
                useFirstShip base
    in
    if isBuild then
        let
            fallbackBase =
                case Editor.firstShip of
                    Just ( firstBase, _ ) ->
                        Just firstBase

                    Nothing ->
                        List.head Editor.bases
        in
        case fallbackBase of
            Just defaultBase ->
                let
                    doc =
                        Dict.get loadedModel.boat.name loadedModel.documents
                            |> Maybe.withDefault defaultBase.document

                    baseToUse =
                        Editor.baseOf doc
                            |> Maybe.withDefault defaultBase

                    ( builtModel, buildCmd ) =
                        openBuilder baseToUse doc loadedModel
                in
                ( builtModel, Cmd.batch [ loadedCmd, buildCmd ] )

            Nothing ->
                ( loadedModel, loadedCmd )

    else
        ( loadedModel, loadedCmd )


{-| Start a new player on `Editor.firstShip` (a rigged starter hull) as "Your
ship", so the builder button opens it; the built-in default boat stays when
it cannot be made.
-}
useFirstShip : Model -> ( Model, Cmd Msg )
useFirstShip model =
    case Editor.firstShip of
        Just ( base, doc ) ->
            case Ingest.validateShip doc of
                Ok spec ->
                    useShip (Ok ( { document = doc, title = hullName model.language base }, spec )) model

                Err _ ->
                    requestParts model

        Nothing ->
            requestParts model


{-| The first seat's course of the map a selection resolves to.
-}
courseOf : Selection -> Course
courseOf selection =
    Archipelago.courseFor (Archipelago.generate (MapParams.resolve selection)) 0


{-| A selection with every part fixed to the map's values, so a shared link
or the previous map shows its concrete map.
-}
exactSelection : MapParams -> Selection
exactSelection map =
    { biome = Exactly map.biome
    , season = Exactly map.season
    , weather = Exactly map.weather
    , seed = map.seed
    }


{-| Set the picker selection and the course of the map it resolves to.
-}
withSelection : Selection -> Model -> Model
withSelection selection model =
    let
        resolved =
            MapParams.resolve selection

        ( course, chart ) =
            if resolved == model.course.map then
                ( model.course, model.chart )

            else
                let
                    nextCourse =
                        courseOf selection
                in
                ( nextCourse, Chart.fromMap nextCourse.map )
    in
    { model | selection = selection, seedText = MapParams.toCode resolved, course = course, chart = chart }


{-| Change the selection from the map picker and write the map (and the
player's build) into the page link.
-}
applySelection : (Selection -> Selection) -> Model -> ( Model, Cmd Msg )
applySelection change model =
    let
        next =
            withSelection (change model.selection) model

        ( refreshed, partsCmd ) =
            syncCourseProps model.course.map next
    in
    ( refreshed, Cmd.batch [ partsCmd, GamePorts.setUrlHash (mapLink refreshed) ] )


{-| Rebuild prop sources when the active map changes so only the active
island palette is loaded and stale palettes are evicted.
-}
syncCourseProps : MapParams -> Model -> ( Model, Cmd Msg )
syncCourseProps prevMap model =
    if model.course.map /= prevMap then
        requestParts model

    else
        ( model, Cmd.none )


{-| The page link of the shipyard: the map, and "Your ship" when selected.
-}
mapLink : Model -> String
mapLink model =
    Ingest.encodeMapHash model.course.map
        (if model.boat.kind == CustomShip then
            Dict.get model.boat.name model.documents

         else
            Nothing
        )


{-| Close the seed field and use what was typed in it: a map code (as in a
shared link) sets the whole map, a number sets the seed, anything else is
dropped.
-}
commitSeed : Model -> ( Model, Cmd Msg )
commitSeed model =
    let
        closed =
            { model | seedEditing = False, seedText = MapParams.toCode (MapParams.resolve model.selection) }

        trimmed =
            String.trim model.seedText

        maybeMap =
            case MapParams.fromCode trimmed of
                Just pasted ->
                    Just pasted

                Nothing ->
                    Ingest.mapFromHash trimmed
    in
    case maybeMap of
        Just pasted ->
            applySelection (\_ -> exactSelection pasted) closed

        Nothing ->
            case String.toInt (String.replace "#" "" trimmed) of
                Just n ->
                    applySelection (\sel -> { sel | seed = clamp 1 999999 n }) closed

                Nothing ->
                    ( closed, Cmd.none )


{-| The next seed for a new map from the finish screen, 1 to 999999 (as Brick Racer's).
-}
nextRandomSeed : Int -> Int
nextRandomSeed seed =
    modBy 999999 (abs (seed * 1664525 + 1013904223)) + 1


{-| A connection without its change of host, to hand on without announcing it.
-}
quietConnection : Multiplayer.Connection -> Multiplayer.Connection
quietConnection connection =
    { connection | change = Multiplayer.NoChange, changeName = "" }


effectiveQuality : Model -> QualityTier
effectiveQuality model =
    Quality.resolveTier
        { safeMode = model.safeMode
        , isMobile = model.tilt.available || model.viewportWidth <= 900
        , mode = model.qualityMode
        , autoTier = model.quality
        }


newSail : Maybe Multiplayer.RoomState -> Model -> Sail.SailModel
newSail room model =
    let
        sail0 =
            Sail.initSail model.language model.boat model.course model.audioMuted room model.tilt model.viewportWidth model.viewportHeight
                |> Sail.setGamepad (Gamepad.state model.gamepad)
                |> Sail.setMusicMuted model.musicMuted
                |> Sail.setShareBase model.baseUrl
                |> Sail.setDifficulty model.difficulty
                |> Sail.setSafeMode model.safeMode
                |> Sail.setPvpShooting model.pvpShooting
                |> Sail.setDynamicSplit model.dynamicSplit
                |> Sail.setUnsinkableHull model.unsinkableHull
                |> withRoomConnection

        -- Only a voyage in a room starts with the room's connection, and
        -- without its change of host: a voyage rebuilt for the host's map
        -- must not announce it again (a voyage first opened in a room does,
        -- see `MultiplayerRoomChanged`).
        withRoomConnection =
            if room /= Nothing then
                Sail.setConnection (quietConnection model.connection)

            else
                identity
    in
    let
        tier =
            effectiveQuality model
    in
    if model.safeMode then
        sail0

    else
        Sail.setQualityMode model.qualityMode tier sail0


silenceAudio : Cmd msg
silenceAudio =
    Ports.updateAudioState
        { active = False
        , windGain = 0
        , windHz = 350
        , washGain = 0
        , washHz = 180
        , hullGain = 0
        , toneHz = 0
        , toneGain = 0
        }


{-| `update`, telling `main.js` when a voyage starts or ends
(`Ports.voyageInProgress`), so a tab the browser kills mid-voyage can be told
from a normal exit on the next load. It also keeps the voyage snapshot
(`keepVoyageSnapshot`).
-}
updateMarkingVoyage : Msg -> Model -> ( Model, Cmd Msg )
updateMarkingVoyage msg model =
    let
        ( next, cmd ) =
            update msg model

        sailing =
            voyageInProgress next

        ( saved, snapshotCmd ) =
            keepVoyageSnapshot msg model next
    in
    if sailing == voyageInProgress model then
        ( saved, Cmd.batch [ cmd, snapshotCmd ] )

    else
        ( saved, Cmd.batch [ cmd, Ports.voyageInProgress sailing, snapshotCmd ] )


{-| The pending snapshot, when it is of the course being sailed.
-}
matchingSnapshot : Model -> Maybe VoyageSnapshot
matchingSnapshot model =
    case model.pendingSnapshot of
        Just snapshot ->
            if snapshot.courseId == model.course.id then
                Just snapshot

            else
                Nothing

        Nothing ->
            Nothing


{-| Start a local (1P solo or 2P hot-seat) voyage, resuming a pending snapshot if
one matches the active course.
-}
startLocalVoyage : Model -> ( Model, Cmd Msg )
startLocalVoyage model =
    case matchingSnapshot model of
        Just snapshot ->
            let
                ( nextModel, restored0, plotCmd ) =
                    Sail.restoreSnapshot snapshot (newSail Nothing model)
                        |> compileBuiltPlots model

                restored =
                    attachHotSeat nextModel restored0
            in
            ( { nextModel
                | viewMode = ViewSailing
                , sailModel = Just { restored | toast = Just ( Toast.ResumedVoyage, 4 ) }
                , pendingSnapshot = Nothing
                , voyageSavedAt = Just restored.simTime
              }
            , Cmd.batch [ GamePorts.calibrateTilt (), Ports.clearVoyageSnapshot (), plotCmd ]
            )

        Nothing ->
            ( { model
                | viewMode = ViewSailing
                , sailModel = Just (attachHotSeat model (newSail Nothing model))
                , voyageSavedAt = Nothing
              }
            , GamePorts.calibrateTilt ()
            )


{-| The voyage time (seconds) between two saved snapshots.
-}
voyageSaveInterval : Float
voyageSaveInterval =
    5


{-| Keep the voyage the player leaves at anchor as their saved game. A voyage
that ended (finished or wrecked) has nothing left to save, so its saved game is
deleted. A voyage in a room is not saved: the room keeps its own crew.
-}
keepSavedGame : Model -> ( Model, Cmd Msg )
keepSavedGame model =
    case model.sailModel of
        Just sail ->
            if sail.multiplayer /= Nothing then
                ( model, Cmd.none )

            else if Hull.wrecked sail.hull then
                ( { model | savedGame = Nothing }, Ports.deleteSavedGame () )

            else if sail.anchored then
                case Sail.captureSnapshot sail of
                    Just snapshot ->
                        let
                            saved =
                                { mapHash = Ingest.encodeMapHash sail.course.map Nothing, snapshot = snapshot }
                        in
                        ( { model | savedGame = Just saved }, Ports.saveSavedGame (SavedGame.toJsonString saved) )

                    Nothing ->
                        ( model, Cmd.none )

            else
                ( model, Cmd.none )

        Nothing ->
            ( model, Cmd.none )


{-| Keep the voyage snapshot for a browser crash (`Ports.saveVoyageSnapshot`,
`Ports.clearVoyageSnapshot`). A voyage that ends normally (finished, wrecked,
or back to the shipyard) clears it. While a voyage is racing it is saved every
`voyageSaveInterval` seconds of voyage time, and when the window loses focus.
Nothing is saved in the shipyard or while the race is not under way
(`Sail.captureSnapshot`).
-}
keepVoyageSnapshot : Msg -> Model -> Model -> ( Model, Cmd Msg )
keepVoyageSnapshot msg before after =
    case ( voyageInProgress before, voyageInProgress after, after.sailModel ) of
        ( True, False, _ ) ->
            ( { after | pendingSnapshot = Nothing, voyageSavedAt = Nothing }
            , Ports.clearVoyageSnapshot ()
            )

        ( _, True, Just sail ) ->
            if saveDue msg after sail then
                case Sail.captureSnapshot sail of
                    Just snapshot ->
                        ( { after | voyageSavedAt = Just sail.simTime }
                        , Ports.saveVoyageSnapshot (VoyageSnapshot.toJsonString snapshot)
                        )

                    Nothing ->
                        ( after, Cmd.none )

            else
                ( after, Cmd.none )

        _ ->
            ( after, Cmd.none )


{-| Whether the snapshot is due: the window lost focus, no snapshot has been
saved yet, or the voyage time has moved on by `voyageSaveInterval` (or the
course was restarted, so the clock went back).
-}
saveDue : Msg -> Model -> Sail.SailModel -> Bool
saveDue msg model sail =
    case msg of
        SailMessage Sail.WindowBlurred ->
            True

        _ ->
            case model.voyageSavedAt of
                Nothing ->
                    True

                Just savedAt ->
                    sail.simTime < savedAt || sail.simTime - savedAt >= voyageSaveInterval


{-| A voyage is on: the Sail page is open and the course is neither finished
nor ended in a wreck.
-}
voyageInProgress : Model -> Bool
voyageInProgress model =
    case ( model.builder, model.viewMode, model.sailModel ) of
        ( Nothing, ViewSailing, Just sail ) ->
            not (Hull.wrecked sail.hull)

        _ ->
            False


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        PartFetched name result ->
            let
                ( requested, reqCmd ) =
                    requestParts { model | partCache = Resolve.updateCache name result Parser.parseFile model.partCache }
            in
            case requested.sailModel of
                Just sModel ->
                    let
                        ( nextModel, nextSail, plotCmd ) =
                            compileBuiltPlots requested sModel
                    in
                    ( { nextModel | sailModel = Just nextSail }, Cmd.batch [ reqCmd, plotCmd ] )

                Nothing ->
                    ( requested, reqCmd )

        HashChanged hash ->
            -- While the ship editor is open it owns the build: a hash the QR
            -- scanner's boot code sets (see `QrCodeScanned`) is not loaded
            -- behind it. Finishing the build sets the page link.
            if model.viewMode == ViewShipyard && model.builder == Nothing then
                let
                    mapped =
                        case Ingest.mapFromHash hash of
                            Just linked ->
                                withSelection (exactSelection linked) model

                            Nothing ->
                                model

                    ( synced, mapCmd ) =
                        syncCourseProps model.course.map mapped
                in
                if Ingest.hasShipPayload hash then
                    let
                        ( loaded, loadCmd ) =
                            loadShip Nothing hash synced
                    in
                    ( loaded, Cmd.batch [ mapCmd, loadCmd ] )

                else
                    ( synced, mapCmd )

            else
                ( model, Cmd.none )

        QrCodeScanned scanned ->
            -- The shared boot code also writes a scanned build link into the
            -- page URL (`game-boot.js`, `onScanned`); the shipyard's link is
            -- put back, as only finishing the build changes it.
            case model.builder of
                Just _ ->
                    let
                        ( next, cmd ) =
                            update (BuildMsg (Build.ScannedCode scanned)) model
                    in
                    ( next, Cmd.batch [ cmd, GamePorts.setUrlHash (mapLink next) ] )

                Nothing ->
                    case ( model.plotBuilder1, model.plotBuilder2 ) of
                        ( Just _, _ ) ->
                            let
                                ( next, cmd ) =
                                    update (PlotBuildMsg1 (Build.ScannedCode scanned)) model
                            in
                            ( next, Cmd.batch [ cmd, GamePorts.setUrlHash (mapLink next) ] )

                        ( Nothing, Just _ ) ->
                            let
                                ( next, cmd ) =
                                    update (PlotBuildMsg2 (Build.ScannedCode scanned)) model
                            in
                            ( next, Cmd.batch [ cmd, GamePorts.setUrlHash (mapLink next) ] )

                        _ ->
                            if model.viewMode == ViewShipyard then
                                scanIntoRoomField scanned model

                            else
                                ( model, Cmd.none )

        QrScannerError err ->
            case model.builder of
                Just _ ->
                    update (BuildMsg (Build.ScannerFailed err)) model

                Nothing ->
                    case ( model.plotBuilder1, model.plotBuilder2 ) of
                        ( Just _, _ ) ->
                            update (PlotBuildMsg1 (Build.ScannerFailed err)) model

                        ( Nothing, Just _ ) ->
                            update (PlotBuildMsg2 (Build.ScannerFailed err)) model

                        _ ->
                            ( model, Cmd.none )

        ScanRoomCode ->
            ( { model | loadError = Nothing }, GamePorts.openQrScanner () )

        PickBiome pick ->
            applySelection (\sel -> { sel | biome = pick }) model

        PickSeason pick ->
            applySelection (\sel -> { sel | season = pick }) model

        PickWeather pick ->
            applySelection (\sel -> { sel | weather = pick }) model

        PickDifficulty difficulty ->
            ( { model | difficulty = difficulty }, Ports.saveDifficulty (Difficulty.toString difficulty) )

        DifficultyLoaded saved ->
            -- The setting saved by an earlier visit; one that cannot be read
            -- leaves the current one.
            ( { model | difficulty = Difficulty.fromString saved |> Maybe.withDefault model.difficulty }, Cmd.none )

        EditSeed ->
            ( { model | seedEditing = True, seedText = MapParams.toCode (MapParams.resolve model.selection) }
            , Task.attempt (\_ -> NoOp) (Dom.focus Shipyard.seedInputId)
            )

        SeedTyped raw ->
            ( { model | seedText = raw }, Cmd.none )

        CommitSeed ->
            if model.seedEditing then
                commitSeed model

            else
                ( model, Cmd.none )

        CopyMapLink ->
            let
                ( next, cmd ) =
                    if model.seedEditing then
                        commitSeed model

                    else
                        ( model, Cmd.none )
            in
            ( next, Cmd.batch [ cmd, GamePorts.copyShareUrl (MapParams.toCode (MapParams.resolve next.selection)) ] )

        NoOp ->
            ( model, Cmd.none )

        BuildHistoryLoaded json ->
            let
                loadedHistory =
                    BuildHistory.fromJson json

                -- Buildings an older version saved into the ships' history move to the
                -- buildings' history: `PlotHistoryLoaded` arrives next and saves them there.
                buildings =
                    BuildHistory.entries loadedHistory
                        |> List.filter isBuildingEntry

                saved =
                    List.foldl (\entry history -> BuildHistory.remove entry.code history) loadedHistory buildings

                loaded =
                    refreshDraft
                        { model
                            | buildHistory = saved
                            , legacyBuildings = buildings
                            , builder =
                                Maybe.map
                                    (\build ->
                                        if Build.isShipMode build then
                                            Build.setHistory saved build

                                        else
                                            build
                                    )
                                    model.builder
                        }

                ( next, nextCmd ) =
                    if model.awaitingLastBuild then
                        useLastBuild { loaded | awaitingLastBuild = False }

                    else
                        ( loaded, Cmd.none )
            in
            ( next, nextCmd )

        PlotHistoryLoaded json ->
            let
                -- The buildings moved out of the ships' history join the saved buildings;
                -- then both histories are saved (the ships' one without them).
                plotHistory =
                    List.foldr BuildHistory.record (BuildHistory.fromJson json) model.legacyBuildings

                saveCmd =
                    if List.isEmpty model.legacyBuildings then
                        Cmd.none

                    else
                        Cmd.batch
                            [ Ports.savePlotHistory (BuildHistory.toJson plotHistory)
                            , Ports.saveBuildHistory (BuildHistory.toJson model.buildHistory)
                            ]

                loaded =
                    { model
                        | plotHistory = plotHistory
                        , legacyBuildings = []
                        , builder =
                            Maybe.map
                                (\build ->
                                    if Build.isShipMode build then
                                        build

                                    else
                                        Build.setHistory plotHistory build
                                )
                                model.builder
                    }
            in
            ( loaded, saveCmd )

        SafeModeChanged on ->
            let
                nextModel =
                    { model | safeMode = on }

                tier =
                    effectiveQuality nextModel
            in
            ( { nextModel
                | sailModel = Maybe.map (Sail.setSafeMode on >> Sail.setQualityMode nextModel.qualityMode tier) model.sailModel
              }
            , Cmd.none
            )

        QualityLoaded raw ->
            let
                nextModel =
                    { model | quality = Quality.fromString raw }

                tier =
                    effectiveQuality nextModel
            in
            ( { nextModel
                | sailModel = Maybe.map (Sail.setQuality tier) model.sailModel
              }
            , Cmd.none
            )

        QualityModeLoaded raw ->
            case Quality.modeFromString raw of
                Just mode ->
                    let
                        nextModel =
                            { model | qualityMode = mode }

                        tier =
                            effectiveQuality nextModel
                    in
                    ( { nextModel
                        | sailModel = Maybe.map (Sail.setQualityMode mode tier) model.sailModel
                      }
                    , Cmd.none
                    )

                Nothing ->
                    ( model, Cmd.none )

        CycleQualityMode ->
            let
                nextMode =
                    Quality.nextMode model.qualityMode

                nextModel =
                    { model | qualityMode = nextMode }

                tier =
                    effectiveQuality nextModel
            in
            ( { nextModel
                | sailModel = Maybe.map (Sail.setQualityMode nextMode tier) model.sailModel
              }
            , Cmd.batch
                [ GamePorts.setQualityMode (Quality.modeToString nextMode)
                , GamePorts.qualityTierChanged (Quality.toString tier)
                ]
            )

        QualityStepDown _ ->
            if not (Quality.isAdaptive model.qualityMode) then
                ( model, Cmd.none )

            else
                case model.sailModel of
                    Just sModel ->
                        let
                            ( nextSail, cmd ) =
                                Sail.stepDownQuality sModel
                        in
                        ( { model
                            | quality = Just nextSail.quality
                            , sailModel = Just nextSail
                          }
                        , cmd
                        )

                    Nothing ->
                        let
                            currentTier =
                                effectiveQuality model

                            nextTier =
                                Quality.stepDown currentTier
                        in
                        if nextTier /= currentTier then
                            ( { model | quality = Just nextTier }
                            , GamePorts.qualityTierChanged (Quality.toString nextTier)
                            )

                        else
                            ( model, Cmd.none )

        VoyageSnapshotFound json ->
            case VoyageSnapshot.fromJsonString json of
                Just snapshot ->
                    ( { model | pendingSnapshot = Just snapshot }, Cmd.none )

                Nothing ->
                    -- Unreadable (another version, or corrupt): drop it.
                    ( model, Ports.clearVoyageSnapshot () )

        StartSailing ->
            case model.playMode of
                Shipyard.OnlineTwoPlayer ->
                    update (StartHostMultiplayer Multiplayer.TwoPlayers) model

                Shipyard.OnlineGridSession ->
                    update (StartHostMultiplayer Multiplayer.GridSession) model

                Shipyard.SoloPlay ->
                    startLocalVoyage model

                Shipyard.HotSeatTwoPlayer ->
                    startLocalVoyage model

        StartHostMultiplayer mode ->
            ( model
            , GamePorts.createMultiplayerRoom
                { roomId = ""
                , courseId = MapParams.toCode model.course.map
                , name = "Host"
                , vehicleHash = sharedShip model
                , maxPlayers = Multiplayer.sessionCapacity mode
                }
            )

        RoomCodeChanged code ->
            ( { model | roomCodeInput = Multiplayer.roomCodeFrom code }, Cmd.none )

        JoinMultiplayer code ->
            ( model
            , GamePorts.joinMultiplayerRoom
                { roomId = Multiplayer.roomCodeFrom code
                , name = "Sailor"
                , vehicleHash = sharedShip model
                }
            )

        MultiplayerRoomChanged rawJson ->
            case SailsRoom.fromPort rawJson of
                SailsRoom.NoRoom ->
                    -- Left the room (or never in one): stay where we are, in no room.
                    ( { model | sailModel = Maybe.map Sail.leaveRoom model.sailModel, connection = Multiplayer.emptyConnection }, Cmd.none )

                SailsRoom.InRoom room ->
                    let
                        -- A joiner sails the host's map.
                        hostMap =
                            if room.role == Multiplayer.JoinedPlayer then
                                MapParams.fromCode room.courseId
                                    |> Maybe.andThen
                                        (\m ->
                                            if m /= model.course.map then
                                                Just m

                                            else
                                                Nothing
                                        )

                            else
                                Nothing
                    in
                    case ( model.sailModel, hostMap ) of
                        ( Just _, Just m ) ->
                            let
                                switched =
                                    withSelection (exactSelection m) model
                            in
                            requestParts { switched | sailModel = Just (newSail (Just room) switched) }

                        ( Just sModel, Nothing ) ->
                            let
                                ( nextSail, sCmd ) =
                                    Sail.update (Sail.UpdateMultiplayerRoom room) sModel
                            in
                            ( { model | sailModel = Just nextSail, quality = Just nextSail.quality }, Cmd.map SailMessage sCmd )

                        ( Nothing, _ ) ->
                            let
                                joined =
                                    case hostMap of
                                        Just m ->
                                            withSelection (exactSelection m) model

                                        Nothing ->
                                            model

                                ( refreshed, partsCmd ) =
                                    syncCourseProps model.course.map
                                        { joined | viewMode = ViewSailing, sailModel = Just (Sail.setConnection model.connection (newSail (Just room) joined)) }
                            in
                            ( refreshed
                            , Cmd.batch
                                [ partsCmd
                                , GamePorts.setUrlHash ("#room=" ++ room.roomId)
                                , GamePorts.calibrateTilt ()

                                -- Joined from a room link: share the selected ship.
                                , if room.role == Multiplayer.JoinedPlayer then
                                    GamePorts.setMultiplayerVehicle (sharedShip model)

                                  else
                                    Cmd.none
                                ]
                            )

                SailsRoom.Unreadable ->
                    ( model, Cmd.none )

        MultiplayerConnectionChanged rawJson ->
            case Decode.decodeValue Multiplayer.decodeConnection rawJson of
                Ok connection ->
                    case model.sailModel of
                        Just sModel ->
                            let
                                ( nextSail, sCmd ) =
                                    Sail.update (Sail.UpdateMultiplayerConnection connection) sModel
                            in
                            ( { model | connection = connection, sailModel = Just nextSail }, Cmd.map SailMessage sCmd )

                        Nothing ->
                            ( { model | connection = connection }, Cmd.none )

                Err _ ->
                    ( model, Cmd.none )

        MultiplayerError err ->
            ( { model
                | loadError = Just err
                , sailModel = model.sailModel |> Maybe.map (\s -> { s | toast = Just ( Toast.NetworkError err, 4 ) })
              }
            , Cmd.none
            )

        MultiplayerVehicleLoaded vehicle ->
            if Dict.member vehicle.id model.remoteShips then
                ( model, Cmd.none )

            else
                case Ingest.decodeSharedShip vehicle.payload of
                    Ingest.SharedBoat name ->
                        ( { model | remoteShips = Dict.insert vehicle.id (RemoteBoat name) model.remoteShips }, Cmd.none )

                    Ingest.SharedBuild decoded ->
                        requestParts
                            { model
                                | remoteShips = Dict.insert vehicle.id RemoteBuild model.remoteShips
                                , documents = Dict.insert (remoteKey vehicle.id) decoded.document model.documents
                            }

                    Ingest.SharedUnusable _ ->
                        ( { model | remoteShips = Dict.insert vehicle.id RemoteUnusable model.remoteShips }, Cmd.none )

        ReturnToShipyard ->
            let
                ( kept, savedCmd ) =
                    keepSavedGame model
            in
            ( { kept
                | viewMode = ViewShipyard
                , sailModel = Nothing
                , roomCodeInput = ""
                , plotBuilder1 = Nothing
                , plotBuilder2 = Nothing
                , flattenQueue = []
                , connection = Multiplayer.emptyConnection
              }
              -- Out of the room, the page's hash is the course's again
              -- (not `#room=`), so a reload does not rejoin the room.
            , Cmd.batch [ GamePorts.leaveMultiplayerRoom (), silenceAudio, savedCmd, GamePorts.setUrlHash (mapLink kept) ]
            )

        SavedGameLoaded json ->
            ( { model | savedGame = SavedGame.fromJsonString json }, Cmd.none )

        ContinueSavedGame ->
            case model.savedGame |> Maybe.andThen (\saved -> Ingest.mapFromHash saved.mapHash |> Maybe.map (\map -> ( map, saved.snapshot ))) of
                Just ( map, snapshot ) ->
                    let
                        selection =
                            exactSelection map

                        onMap =
                            withSelection selection model

                        ( nextModel, restored0, plotCmd ) =
                            Sail.restoreSnapshot snapshot (newSail Nothing onMap)
                                |> compileBuiltPlots onMap

                        restored =
                            attachHotSeat nextModel restored0
                    in
                    ( { nextModel
                        | viewMode = ViewSailing
                        , sailModel = Just { restored | toast = Just ( Toast.ResumedVoyage, 4 ) }
                        , voyageSavedAt = Just restored.simTime
                      }
                    , Cmd.batch [ GamePorts.calibrateTilt (), plotCmd ]
                    )

                Nothing ->
                    ( model, Cmd.none )

        DeleteSavedGame ->
            ( { model | savedGame = Nothing }
            , Cmd.batch
                [ Ports.deleteSavedGame ()

                -- The delete button goes away: keyboard focus moves to the
                -- set-sail button instead of being lost.
                , Task.attempt (\_ -> NoOp) (Dom.focus Shipyard.sailButtonId)
                ]
            )

        ToggleMute ->
            ( { model
                | audioMuted = not model.audioMuted
                , sailModel = model.sailModel |> Maybe.map (\s -> { s | audioMuted = not model.audioMuted })
              }
            , GamePorts.setAudioMuted (not model.audioMuted)
            )

        ToggleMusic ->
            ( { model
                | musicMuted = not model.musicMuted
                , sailModel = model.sailModel |> Maybe.map (\s -> { s | musicMuted = not model.musicMuted })
              }
            , Ports.setMusicMuted (not model.musicMuted)
            )

        MusicMutedLoaded saved ->
            ( { model
                | musicMuted = saved
                , sailModel = model.sailModel |> Maybe.map (\s -> { s | musicMuted = saved })
              }
            , Cmd.none
            )

        TiltStatusChanged status ->
            ( { model
                | tilt = status
                , sailModel = model.sailModel |> Maybe.map (\s -> { s | tilt = status, tiltSteer = 0 })
              }
            , if status.available && status.enabled then
                GamePorts.requestTiltPermission ()

              else
                Cmd.none
            )

        GamepadUpdated raw ->
            handleGamepadUpdate raw model

        ShipyardTick dt ->
            if model.shipyardMotionPaused then
                ( model, Cmd.none )

            else
                ( { model | shipyardTime = model.shipyardTime + min 0.05 (dt / 1000) }, Cmd.none )

        BuildTick dtMs ->
            case model.builder of
                Just build ->
                    let
                        dtSec =
                            min 0.05 (dtMs / 1000)

                        ( ticked, tickCmd ) =
                            build
                                |> Build.setXboxConnected (Gamepad.isConnected model.gamepad)
                                |> Build.tickGamepad dtSec (Gamepad.state model.gamepad)
                    in
                    ( { model | builder = Just ticked }, Cmd.map BuildMsg tickCmd )

                Nothing ->
                    ( model, Cmd.none )

        ToggleShipyardMotion ->
            ( { model | shipyardMotionPaused = not model.shipyardMotionPaused }, Cmd.none )

        ToggleShipyardHelp ->
            ( { model | shipyardHelpOpen = not model.shipyardHelpOpen }, Cmd.none )

        SetPlayMode mode ->
            ( { model | playMode = mode }, Cmd.none )

        SelectPlayerSlot slot ->
            ( { model | activeSlot = slot }, Cmd.none )

        ToggleFourthFraming ->
            ( { model | fourthFraming = not model.fourthFraming }, Cmd.none )

        TogglePvpShooting ->
            ( { model | pvpShooting = not model.pvpShooting }, Cmd.none )

        ToggleDynamicSplit ->
            ( { model | dynamicSplit = not model.dynamicSplit }, Cmd.none )

        ToggleUnsinkableHull ->
            ( { model | unsinkableHull = not model.unsinkableHull }, Cmd.none )

        ToggleFreeBuilding ->
            ( { model | freeBuilding = not model.freeBuilding }, Cmd.none )

        ToggleFullscreen ->
            ( model, GamePorts.toggleFullscreen () )

        FullscreenChanged fs ->
            ( { model | isFullscreen = fs }, Cmd.none )

        ViewportResized dims ->
            let
                halfDims =
                    splitHalfDims dims.width dims.height

                sized =
                    { model
                        | viewportWidth = dims.width
                        , viewportHeight = dims.height
                        , sailModel = model.sailModel |> Maybe.map (\s -> { s | viewportWidth = dims.width, viewportHeight = dims.height })
                    }

                ( withMainBuilder, mainCmd ) =
                    case sized.builder of
                        Just build ->
                            let
                                ( nextBuild, buildCmd ) =
                                    Build.resize dims.width dims.height build
                            in
                            ( { sized | builder = Just nextBuild }, Cmd.map BuildMsg buildCmd )

                        Nothing ->
                            ( sized, Cmd.none )

                ( withPlot1, plot1Cmd ) =
                    case withMainBuilder.plotBuilder1 of
                        Just b1 ->
                            let
                                ( nextB1, b1Cmd ) =
                                    Build.resize halfDims.width halfDims.height b1

                                ( cnt, clearedB1 ) =
                                    Build.consumeNewFlattens nextB1
                            in
                            ( { withMainBuilder
                                | plotBuilder1 = Just clearedB1
                                , flattenQueue = withMainBuilder.flattenQueue ++ List.repeat cnt 1
                              }
                            , Cmd.map PlotBuildMsg1 b1Cmd
                            )

                        Nothing ->
                            ( withMainBuilder, Cmd.none )

                ( withPlot2, plot2Cmd ) =
                    case withPlot1.plotBuilder2 of
                        Just b2 ->
                            let
                                ( nextB2, b2Cmd ) =
                                    Build.resize halfDims.width halfDims.height b2

                                ( cnt, clearedB2 ) =
                                    Build.consumeNewFlattens nextB2
                            in
                            ( { withPlot1
                                | plotBuilder2 = Just clearedB2
                                , flattenQueue = withPlot1.flattenQueue ++ List.repeat cnt 2
                              }
                            , Cmd.map PlotBuildMsg2 b2Cmd
                            )

                        Nothing ->
                            ( withPlot1, Cmd.none )
            in
            ( withPlot2, Cmd.batch [ mainCmd, plot1Cmd, plot2Cmd ] )

        StartBuild hullId ->
            case List.filter (\b -> b.id == hullId) Editor.bases |> List.head of
                Just base ->
                    openBuilder base base.document model

                Nothing ->
                    ( model, Cmd.none )

        EditShip ->
            case builderTarget model of
                Just ( base, doc ) ->
                    openBuilder base doc model

                Nothing ->
                    case model.playMode of
                        Shipyard.HotSeatTwoPlayer ->
                            if model.activeSlot == Shipyard.SlotPlayer2 then
                                case Editor.firstShip of
                                    Just ( base, doc ) ->
                                        openBuilder base doc model

                                    Nothing ->
                                        ( model, Cmd.none )

                            else
                                ( model, Cmd.none )

                        Shipyard.SoloPlay ->
                            ( model, Cmd.none )

                        Shipyard.OnlineTwoPlayer ->
                            ( model, Cmd.none )

                        Shipyard.OnlineGridSession ->
                            ( model, Cmd.none )

        BuildMsg buildMsg ->
            case model.builder of
                Just build ->
                    let
                        ( nextBuild, buildCmd, outcome ) =
                            Build.update buildMsg build
                    in
                    applyBuilderOutcome nextBuild buildCmd outcome model

                Nothing ->
                    ( model, Cmd.none )

        PlotBuildMsg1 buildMsg ->
            case model.plotBuilder1 of
                Just build ->
                    let
                        ( nextBuild, buildCmd, outcome ) =
                            Build.update buildMsg build
                    in
                    applyPlotBuilderOutcome 1 nextBuild buildCmd outcome model

                Nothing ->
                    ( model, Cmd.none )

        PlotBuildMsg2 buildMsg ->
            case model.plotBuilder2 of
                Just build ->
                    let
                        ( nextBuild, buildCmd, outcome ) =
                            Build.update buildMsg build
                    in
                    applyPlotBuilderOutcome 2 nextBuild buildCmd outcome model

                Nothing ->
                    ( model, Cmd.none )

        PlotGeometryFlattened payload ->
            routePlotGeometry True payload model

        PlotGeometryFlattenFailed err ->
            routePlotGeometry False err model

        SailMessage (Sail.OpenPlotBuilder req) ->
            case model.sailModel of
                Just sModel ->
                    if sModel.player2 /= Nothing then
                        openSplitPlotBuilder 1 req sModel model

                    else
                        let
                            ( build, buildCmd ) =
                                Build.initPlotWithPartCache model.partCache
                                    { ldrawBase = model.ldrawBase
                                    , ldrawFallbackBase = model.ldrawFallbackBase
                                    , supportsPointerEvents = model.supportsPointerEvents
                                    , language = model.language
                                    , width = model.viewportWidth
                                    , height = model.viewportHeight
                                    }
                                    { plotId = req.plot.id
                                    , budgetCoins = sModel.progress.coins
                                    , existingBricks = req.existingBricks
                                    , footprintStuds = ( req.plot.widthStuds, req.plot.depthStuds )
                                    , maxHeightPlates = 24
                                    }
                                    req.existingDoc
                        in
                        ( { model
                            | builder =
                                Just
                                    (build
                                        |> Build.setMinSceneRadius plotWorldSceneRadius
                                        |> Build.setHistory model.plotHistory
                                        |> Build.setShareBase model.baseUrl
                                        |> Build.setFreeBuilding model.freeBuilding
                                    )
                            , loadError = Nothing
                          }
                        , Cmd.map BuildMsg buildCmd
                        )

                Nothing ->
                    ( model, Cmd.none )

        SailMessage (Sail.OpenPlotBuilderP2 req) ->
            case model.sailModel of
                Just sModel ->
                    openSplitPlotBuilder 2 req sModel model

                Nothing ->
                    ( model, Cmd.none )

        SailMessage Sail.ReturnToShipyard ->
            update ReturnToShipyard model

        SailMessage Sail.ContinueSolo ->
            -- Leave the room but sail on alone; the page's hash becomes the
            -- solo course's, so a reload does not rejoin the room.
            ( model, Cmd.batch [ GamePorts.leaveMultiplayerRoom (), GamePorts.setUrlHash (mapLink model) ] )

        SailMessage Sail.ToggleMute ->
            update ToggleMute model

        SailMessage Sail.ToggleMusic ->
            update ToggleMusic model

        SailMessage Sail.NewMap ->
            let
                sel =
                    model.selection

                ( next, _ ) =
                    update ReturnToShipyard (withSelection { sel | seed = nextRandomSeed sel.seed } model)

                ( refreshed, partsCmd ) =
                    syncCourseProps model.course.map next
            in
            ( refreshed
            , Cmd.batch [ partsCmd, GamePorts.leaveMultiplayerRoom (), silenceAudio, GamePorts.setUrlHash (mapLink refreshed) ]
            )

        SailMessage sMsg ->
            case model.sailModel of
                Just sModel ->
                    let
                        releasedModel =
                            case sMsg of
                                Sail.WindowBlurred ->
                                    { model | gamepad = Gamepad.release model.gamepad, gamepad2 = Gamepad.release model.gamepad2 }

                                Sail.VisibilityChanged _ ->
                                    { model | gamepad = Gamepad.release model.gamepad, gamepad2 = Gamepad.release model.gamepad2 }

                                _ ->
                                    model

                        -- The ship's built cannons, so shots leave from
                        -- their muzzles; the mesh may arrive after the
                        -- voyage starts, so it is looked up on every message.
                        cannons =
                            Dict.get sModel.boat.name releasedModel.meshes
                                |> Maybe.map .cannons
                                |> Maybe.withDefault []

                        p2Synced =
                            case sModel.player2 of
                                Just p2 ->
                                    let
                                        c2 =
                                            Dict.get p2.boat.name releasedModel.meshes
                                                |> Maybe.map .cannons
                                                |> Maybe.withDefault []
                                    in
                                    Sail.setCannons2 c2 { sModel | cannons = cannons }

                                Nothing ->
                                    { sModel | cannons = cannons }

                        ( steppedSail, sCmd ) =
                            Sail.update sMsg p2Synced

                        nextSail =
                            case sMsg of
                                Sail.Tick _ ->
                                    Sail.ensureRenderMeshes steppedSail

                                _ ->
                                    steppedSail

                        ( withTickedBuilders, tickCmds ) =
                            case sMsg of
                                Sail.Tick dtMs ->
                                    let
                                        dtSec =
                                            min 0.05 (dtMs / 1000)

                                        tickPlotSlot slot pad maybeB =
                                            case maybeB of
                                                Just b ->
                                                    if Gamepad.isConnected pad then
                                                        let
                                                            ( tickedB, bCmd ) =
                                                                b
                                                                    |> Build.setXboxConnected True
                                                                    |> Build.tickGamepad dtSec (Gamepad.state pad)

                                                            ( newFlats, clearedB ) =
                                                                Build.consumeNewFlattens tickedB
                                                        in
                                                        ( Just clearedB, bCmd, List.repeat newFlats slot )

                                                    else
                                                        ( Just b, Cmd.none, [] )

                                                Nothing ->
                                                    ( Nothing, Cmd.none, [] )

                                        ( ticked1, b1Cmd, flats1 ) =
                                            tickPlotSlot 1 releasedModel.gamepad releasedModel.plotBuilder1

                                        ( ticked2, b2Cmd, flats2 ) =
                                            tickPlotSlot 2 releasedModel.gamepad2 releasedModel.plotBuilder2
                                    in
                                    ( { releasedModel
                                        | plotBuilder1 = ticked1
                                        , plotBuilder2 = ticked2
                                        , flattenQueue = releasedModel.flattenQueue ++ flats1 ++ flats2
                                      }
                                    , [ Cmd.map PlotBuildMsg1 b1Cmd, Cmd.map PlotBuildMsg2 b2Cmd ]
                                    )

                                Sail.RestartCourse ->
                                    ( { releasedModel
                                        | plotBuilder1 = Nothing
                                        , plotBuilder2 = Nothing
                                        , flattenQueue = []
                                      }
                                    , []
                                    )

                                _ ->
                                    ( releasedModel, [] )

                        finalSail =
                            case sMsg of
                                Sail.RestartCourse ->
                                    Sail.setBuildingFlags False False nextSail

                                _ ->
                                    nextSail
                    in
                    ( { withTickedBuilders | sailModel = Just finalSail, quality = Just finalSail.quality }, Cmd.batch (Cmd.map SailMessage sCmd :: tickCmds) )

                Nothing ->
                    ( model, Cmd.none )


handleGamepadUpdate : Gamepad.State -> Model -> ( Model, Cmd Msg )
handleGamepadUpdate raw model =
    if raw.slot == 1 then
        let
            ( nextPad2, edges2 ) =
                Gamepad.update raw model.gamepad2

            m2 =
                { model | gamepad2 = nextPad2 }
        in
        case ( m2.builder, m2.viewMode, m2.sailModel ) of
            ( Nothing, ViewSailing, Just sModel ) ->
                if m2.shipyardHelpOpen then
                    ( m2, Cmd.none )

                else
                    case m2.plotBuilder2 of
                        Just b2 ->
                            let
                                synced2 =
                                    Build.setXboxConnected (Gamepad.isConnected nextPad2) b2

                                ( nextBuild, buildCmd, outcome ) =
                                    Build.handleGamepad (Gamepad.state nextPad2) edges2 synced2
                            in
                            applyPlotBuilderOutcome 2 nextBuild buildCmd outcome { m2 | plotBuilder2 = Just nextBuild }

                        Nothing ->
                            case sModel.player2 of
                                Just p2 ->
                                    if Hull.wrecked sModel.hull && Hull.wrecked p2.hull && edges2.b && not sModel.tradeOpen && not p2.tradeOpen then
                                        update ReturnToShipyard m2

                                    else
                                        update (SailMessage (Sail.GamepadInputP2 (Gamepad.state nextPad2) edges2)) m2

                                Nothing ->
                                    ( m2, Cmd.none )

            _ ->
                ( m2, Cmd.none )

    else if raw.slot /= 0 then
        ( model, Cmd.none )

    else
        let
            ( nextPad, edges ) =
                Gamepad.update raw model.gamepad

            xbox1 =
                Gamepad.isConnected nextPad

            m1 =
                { model | gamepad = nextPad }

            nextCycle options current =
                case options of
                    [] ->
                        current

                    first :: _ ->
                        let
                            go list =
                                case list of
                                    x :: y :: rest ->
                                        if x == current then
                                            y

                                        else
                                            go (y :: rest)

                                    _ ->
                                        first
                        in
                        go options

            shownSelection =
                MapParams.resolve m1.selection
        in
        case ( m1.builder, m1.viewMode, m1.sailModel ) of
            ( Just build, _, _ ) ->
                let
                    synced =
                        Build.setXboxConnected xbox1 build

                    ( nextBuild, buildCmd, outcome ) =
                        Build.handleGamepad (Gamepad.state nextPad) edges synced
                in
                applyBuilderOutcome nextBuild buildCmd outcome { m1 | builder = Just nextBuild }

            ( Nothing, ViewSailing, Just sModel ) ->
                case m1.plotBuilder1 of
                    Just b1 ->
                        let
                            synced1 =
                                Build.setXboxConnected xbox1 b1

                            ( nextBuild, buildCmd, outcome ) =
                                Build.handleGamepad (Gamepad.state nextPad) edges synced1
                        in
                        applyPlotBuilderOutcome 1 nextBuild buildCmd outcome { m1 | plotBuilder1 = Just nextBuild }

                    Nothing ->
                        if sModel.graphics.lost && GraphicsLoss.gaveUp sModel.graphics && (edges.b || edges.back) then
                            update ReturnToShipyard m1

                        else if Hull.wrecked sModel.hull && edges.b && not sModel.showHelp && not sModel.showRoomQr && not sModel.tradeOpen then
                            update ReturnToShipyard m1

                        else if sModel.anchored && sModel.landParty == Aboard && not sModel.showHelp && not sModel.showRoomQr && not sModel.tradeOpen && edges.back then
                            update ReturnToShipyard m1

                        else
                            update (SailMessage (Sail.GamepadInput (Gamepad.state nextPad) edges)) m1

            _ ->
                if m1.shipyardHelpOpen then
                    if edges.b || edges.back || edges.start then
                        update ToggleShipyardHelp m1

                    else
                        ( m1, Cmd.none )

                else if not m1.seedEditing then
                    let
                        focusOrder =
                            [ Shipyard.FocusBuild, Shipyard.FocusSail ]
                                ++ (if m1.playMode == Shipyard.HotSeatTwoPlayer then
                                        [ Shipyard.FocusSlotP1, Shipyard.FocusSlotP2 ]

                                    else
                                        []
                                   )
                                ++ [ Shipyard.FocusBiome, Shipyard.FocusSeason, Shipyard.FocusWeather, Shipyard.FocusDifficulty ]
                                ++ [ Shipyard.FocusMode1P
                                   , Shipyard.FocusMode2P
                                   , Shipyard.FocusModeOnline2P
                                   , Shipyard.FocusModeOnline8P
                                   , Shipyard.FocusFourthFraming
                                   , Shipyard.FocusPvpShooting
                                   , Shipyard.FocusDynamicSplit
                                   , Shipyard.FocusUnsinkableHull
                                   , Shipyard.FocusFreeBuilding
                                   , Shipyard.FocusQualityMode
                                   , Shipyard.FocusMusic
                                   ]
                                ++ (if xbox1 then
                                        [ Shipyard.FocusFullscreen ]

                                    else
                                        []
                                   )
                                ++ [ Shipyard.FocusMute, Shipyard.FocusHelp ]

                        moveFocus dir =
                            let
                                curIdx =
                                    focusOrder
                                        |> List.indexedMap Tuple.pair
                                        |> List.filter (\( _, f ) -> f == m1.shipyardFocus)
                                        |> List.head
                                        |> Maybe.map Tuple.first
                                        |> Maybe.withDefault 0

                                len =
                                    max 1 (List.length focusOrder)

                                nextFocus =
                                    focusOrder
                                        |> List.drop (modBy len (curIdx + dir))
                                        |> List.head
                                        |> Maybe.withDefault Shipyard.FocusSail
                            in
                            ( { m1 | shipyardFocus = nextFocus }, Cmd.none )

                        openShipEditor m =
                            case builderTarget m of
                                Just _ ->
                                    update EditShip m

                                Nothing ->
                                    case List.head Editor.bases of
                                        Just b ->
                                            update (StartBuild b.id) m

                                        Nothing ->
                                            ( m, Cmd.none )

                        startOrContinue m =
                            if m.savedGame /= Nothing && not (Shipyard.isOnlineMode m.playMode) then
                                update ContinueSavedGame m

                            else
                                update StartSailing m

                        activateFocused =
                            case m1.shipyardFocus of
                                Shipyard.FocusBuild ->
                                    openShipEditor m1

                                Shipyard.FocusSail ->
                                    startOrContinue m1

                                Shipyard.FocusBiome ->
                                    update (PickBiome (Exactly (nextCycle MapParams.allBiomes shownSelection.biome))) m1

                                Shipyard.FocusSeason ->
                                    update (PickSeason (Exactly (nextCycle MapParams.allSeasons shownSelection.season))) m1

                                Shipyard.FocusWeather ->
                                    update (PickWeather (Exactly (nextCycle (MapParams.allowedWeathers shownSelection.biome shownSelection.season) shownSelection.weather))) m1

                                Shipyard.FocusDifficulty ->
                                    update (PickDifficulty (Difficulty.next m1.difficulty)) m1

                                Shipyard.FocusMode1P ->
                                    update (SetPlayMode Shipyard.SoloPlay) m1

                                Shipyard.FocusMode2P ->
                                    update (SetPlayMode Shipyard.HotSeatTwoPlayer) m1

                                Shipyard.FocusModeOnline2P ->
                                    update (SetPlayMode Shipyard.OnlineTwoPlayer) m1

                                Shipyard.FocusModeOnline8P ->
                                    update (SetPlayMode Shipyard.OnlineGridSession) m1

                                Shipyard.FocusSlotP1 ->
                                    update (SelectPlayerSlot Shipyard.SlotPlayer1) m1

                                Shipyard.FocusSlotP2 ->
                                    update (SelectPlayerSlot Shipyard.SlotPlayer2) m1

                                Shipyard.FocusFourthFraming ->
                                    update ToggleFourthFraming m1

                                Shipyard.FocusPvpShooting ->
                                    update TogglePvpShooting m1

                                Shipyard.FocusDynamicSplit ->
                                    update ToggleDynamicSplit m1

                                Shipyard.FocusUnsinkableHull ->
                                    update ToggleUnsinkableHull m1

                                Shipyard.FocusFreeBuilding ->
                                    update ToggleFreeBuilding m1

                                Shipyard.FocusQualityMode ->
                                    update CycleQualityMode m1

                                Shipyard.FocusMusic ->
                                    update ToggleMusic m1

                                Shipyard.FocusFullscreen ->
                                    update ToggleFullscreen m1

                                Shipyard.FocusMute ->
                                    update ToggleMute m1

                                Shipyard.FocusHelp ->
                                    update ToggleShipyardHelp m1
                    in
                    if edges.start then
                        update ToggleShipyardHelp m1

                    else if edges.back then
                        update ToggleMute m1

                    else if edges.x then
                        openShipEditor m1

                    else if edges.lb then
                        if m1.playMode == Shipyard.HotSeatTwoPlayer then
                            update (SelectPlayerSlot Shipyard.SlotPlayer1) m1

                        else
                            update (SetPlayMode Shipyard.SoloPlay) m1

                    else if edges.rb then
                        if m1.playMode == Shipyard.HotSeatTwoPlayer then
                            update (SelectPlayerSlot Shipyard.SlotPlayer2) m1

                        else
                            update (SetPlayMode Shipyard.HotSeatTwoPlayer) m1

                    else if edges.b then
                        ( { m1 | shipyardFocus = Shipyard.FocusSail }, Cmd.none )

                    else if Gamepad.navLeft edges || Gamepad.navUp edges then
                        moveFocus -1

                    else if Gamepad.navRight edges || Gamepad.navDown edges then
                        moveFocus 1

                    else if edges.a then
                        activateFocused

                    else
                        ( m1, Cmd.none )

                else
                    ( m1, Cmd.none )


{-| A code scanned from the shipyard's room field: a room link or bare room
code fills the field. A ship build link is left to the shared boot code, which
puts it in the page URL and so loads it as "Your ship" (`HashChanged`); any
other code says that it holds no room.
-}
scanIntoRoomField : String -> Model -> ( Model, Cmd Msg )
scanIntoRoomField scanned model =
    case SailsRoom.scannedRoomCode scanned of
        Just code ->
            ( { model | roomCodeInput = code, loadError = Nothing }, Cmd.none )

        Nothing ->
            case QrShare.parseScanned scanned of
                Ok _ ->
                    ( model, Cmd.none )

                Err _ ->
                    ( { model | loadError = Just (SailsI18n.qrScanNotARoom model.language) }, Cmd.none )


{-| What this player shares as their ship in a room: a built-in boat by name,
a loaded build as a build link.
-}
sharedShip : Model -> String
sharedShip model =
    if model.boat.kind == CustomShip then
        Dict.get model.boat.name model.documents
            |> Maybe.map Ingest.encodeShipLink
            |> Maybe.withDefault Boats.default.name

    else
        model.boat.name


{-| Key of another player's shared build in `documents` and `meshes`.
-}
remoteKey : String -> String
remoteKey id =
    "vehicle:" ++ id


{-| Geometry of another player's ship by vehicle id, and whether it is still
on its way (the default boat is drawn meanwhile).
-}
remoteShipFor : Model -> String -> { mesh : Maybe ShipMesh, loading : Bool }
remoteShipFor model id =
    let
        fallback loading =
            { mesh = Dict.get Boats.default.name model.meshes, loading = loading }
    in
    if String.isEmpty id then
        fallback False

    else
        case Dict.get id model.remoteShips of
            Just (RemoteBoat name) ->
                { mesh = Dict.get name model.meshes, loading = False }

            Just RemoteBuild ->
                case Dict.get (remoteKey id) model.meshes of
                    Just mesh ->
                        { mesh = Just mesh, loading = False }

                    Nothing ->
                        fallback True

            Just RemoteUnusable ->
                fallback False

            Nothing ->
                fallback True


{-| Decode, check and add a ship from a build link, LDraw text, or bytes the
JS runtime already inflated. A valid ship becomes "Your ship" and is
selected; an invalid one leaves the boats as they were and shows why.
-}
loadShip : Maybe (List Int) -> String -> Model -> ( Model, Cmd Msg )
loadShip bytes input model =
    let
        checked =
            Ingest.decodeShipInput bytes input
                |> Result.andThen (\decoded -> Ingest.validateShip decoded.document |> Result.map (\spec -> ( decoded, spec )))

        linked =
            case checked of
                Ok ( decoded, _ ) ->
                    refreshDraft { model | linkedShip = Just (Ingest.encodeShipLink decoded.document) }

                Err _ ->
                    model
    in
    useShip checked linked


{-| Make a checked build "Your ship" and select it, or show why it is not a
ship.
-}
useShip : Result String ( Ingest.DecodedShip, Sails.Types.ShipSpec ) -> Model -> ( Model, Cmd Msg )
useShip checked model =
    case checked of
        Ok ( decoded, spec ) ->
            let
                ship =
                    Boats.custom decoded.title (Handling.fromSpec spec)
            in
            requestParts
                { model
                    | customShip = Just ship
                    , boat = ship
                    , documents = Dict.insert ship.name decoded.document model.documents
                    , meshes = Dict.remove ship.name model.meshes
                    , loadError = Nothing
                }

        Err err ->
            ( { model | loadError = Just err }, Cmd.none )


{-| Sail the last used build (the newest saved one, `draft`) when the page
was opened without a build in its link. Without a saved build the starter
hull stays.
-}
useLastBuild : Model -> ( Model, Cmd Msg )
useLastBuild model =
    case model.draft of
        Just ( base, doc ) ->
            let
                ( next, cmd ) =
                    useShip (Ingest.validateShip doc |> Result.map (\spec -> ( { document = doc, title = hullName model.language base }, spec ))) model
            in
            case next.loadError of
                Nothing ->
                    ( next, Cmd.batch [ cmd, GamePorts.setUrlHash (Ingest.encodeMapHash next.course.map (Just doc)) ] )

                Just _ ->
                    ( model, Cmd.none )

        Nothing ->
            ( model, Cmd.none )


{-| Open the ship editor on a build standing on `base`.
-}
openBuilder : Editor.Base -> Document -> Model -> ( Model, Cmd Msg )
openBuilder base doc model =
    let
        ( build, buildCmd ) =
            Build.init
                { ldrawBase = model.ldrawBase
                , ldrawFallbackBase = model.ldrawFallbackBase
                , supportsPointerEvents = model.supportsPointerEvents
                , language = model.language
                , width = model.viewportWidth
                , height = model.viewportHeight
                }
                base
                doc
    in
    ( { model
        | builder =
            Just
                (Build.setHistory model.buildHistory build
                    |> Build.setShareBase model.baseUrl
                    |> Build.setXboxConnected (Gamepad.isConnected model.gamepad)
                )
        , loadError = Nothing
      }
    , Cmd.map BuildMsg buildCmd
    )


applyBuilderOutcome : Build.Model -> Cmd Build.Msg -> Build.Outcome -> Model -> ( Model, Cmd Msg )
applyBuilderOutcome nextBuild buildCmd outcome model =
    let
        withHistory =
            if Build.isShipMode nextBuild then
                { model | buildHistory = Build.history nextBuild }

            else
                { model | plotHistory = Build.history nextBuild }
    in
    case outcome of
        Build.Stay ->
            ( { withHistory | builder = Just nextBuild }, Cmd.map BuildMsg buildCmd )

        Build.Quit ->
            ( refreshDraft { withHistory | builder = Nothing }, Cmd.map BuildMsg buildCmd )

        Build.Finished doc ->
            case nextBuild.mode of
                Build.ShipMode _ ->
                    if model.playMode == Shipyard.HotSeatTwoPlayer && model.activeSlot == Shipyard.SlotPlayer2 then
                        case Ingest.validateShip doc of
                            Ok spec ->
                                let
                                    title =
                                        "P2 " ++ hullName model.language nextBuild.base

                                    p2Ship =
                                        Boats.customNamed Boats.playerTwoCustomName title (Handling.fromSpec spec)

                                    ( nextModel, partsCmd ) =
                                        requestParts
                                            { withHistory
                                                | playerTwoBoat = Just p2Ship
                                                , documents = Dict.insert p2Ship.name doc withHistory.documents
                                                , meshes = Dict.remove p2Ship.name withHistory.meshes
                                                , builder = Nothing
                                                , loadError = Nothing
                                            }
                                in
                                ( nextModel, Cmd.batch [ partsCmd, Cmd.map BuildMsg buildCmd ] )

                            Err _ ->
                                ( { withHistory | builder = Just nextBuild }, Cmd.map BuildMsg buildCmd )

                    else
                        let
                            ( next, cmd ) =
                                useShip (Ingest.validateShip doc |> Result.map (\spec -> ( { document = doc, title = hullName model.language nextBuild.base }, spec ))) withHistory
                        in
                        case next.loadError of
                            Nothing ->
                                ( refreshDraft { next | builder = Nothing, linkedShip = Nothing }
                                , Cmd.batch
                                    [ cmd
                                    , Cmd.map BuildMsg buildCmd
                                    , GamePorts.setUrlHash (Ingest.encodeMapHash next.course.map (Just doc))
                                    , GamePorts.carryBuildToClub
                                        { game = "sails"
                                        , hash = Ingest.encodeShipLink doc
                                        , title = hullName model.language nextBuild.base
                                        }
                                    ]
                                )

                            Just _ ->
                                ( { withHistory | builder = Just nextBuild }, Cmd.map BuildMsg buildCmd )

                Build.PlotMode plotCfg ->
                    case model.sailModel of
                        Just sModel ->
                            let
                                maybePlot =
                                    sModel.islandMeshes
                                        |> List.concatMap .plots
                                        |> List.filter (\p -> p.id == plotCfg.plotId)
                                        |> List.head
                            in
                            case maybePlot of
                                Just plot ->
                                    let
                                        brickCount =
                                            Editor.brickCount doc

                                        deltaCost =
                                            if withHistory.freeBuilding then
                                                0

                                            else
                                                brickCount - plotCfg.existingBricks

                                        ldraw =
                                            Writer.writeDocument doc

                                        built =
                                            { doc = doc
                                            , ldraw = ldraw
                                            , brickCount = brickCount
                                            }

                                        propModel =
                                            BrickProps.buildWith (Render.propDetailOptions "dec:house:cottage") ldraw model.partCache

                                        progress =
                                            sModel.progress

                                        updatedSail =
                                            { sModel | progress = { progress | coins = max 0 (progress.coins - deltaCost) } }
                                                |> Sail.applyBuiltPlot plot built propModel

                                        needed =
                                            (BrickProps.progress ldraw model.partCache).needed
                                    in
                                    ( { withHistory
                                        | sailModel = Just updatedSail
                                        , builder = Nothing
                                        , viewMode = ViewSailing
                                        , partCache = Resolve.markLoading needed model.partCache
                                      }
                                    , Cmd.batch
                                        [ Cmd.map BuildMsg buildCmd
                                        , PartLoading.fetchParts model.resolver PartFetched needed
                                        ]
                                    )

                                Nothing ->
                                    ( { withHistory | builder = Nothing, viewMode = ViewSailing }, Cmd.map BuildMsg buildCmd )

                        Nothing ->
                            ( { withHistory | builder = Nothing }, Cmd.map BuildMsg buildCmd )


splitHalfDims : Int -> Int -> { width : Int, height : Int }
splitHalfDims w h =
    if w >= h then
        { width = max 1 (w // 2), height = max 1 h }

    else
        { width = max 1 w, height = max 1 (h // 2) }


openSplitPlotBuilder : Int -> Sail.PlotBuildRequest -> Sail.SailModel -> Model -> ( Model, Cmd Msg )
openSplitPlotBuilder slot req sModel model =
    let
        otherBuilder =
            if slot == 1 then
                model.plotBuilder2

            else
                model.plotBuilder1

        busy =
            (otherBuilder |> Maybe.andThen Build.plotId) == Just req.plot.id
    in
    if busy then
        let
            busyToast =
                Just ( Toast.PlotBusy, 2.2 )

            toastedSail =
                if slot == 1 then
                    { sModel | toast = busyToast }

                else
                    { sModel | player2 = Maybe.map (\p2 -> { p2 | toast = busyToast }) sModel.player2 }
        in
        ( { model | sailModel = Just toastedSail }, Cmd.none )

    else
        let
            halfDims =
                splitHalfDims model.viewportWidth model.viewportHeight

            pad =
                if slot == 1 then
                    model.gamepad

                else
                    model.gamepad2

            ( build, buildCmd ) =
                Build.initPlotWithPartCache model.partCache
                    { ldrawBase = model.ldrawBase
                    , ldrawFallbackBase = model.ldrawFallbackBase
                    , supportsPointerEvents = model.supportsPointerEvents
                    , language = model.language
                    , width = halfDims.width
                    , height = halfDims.height
                    }
                    { plotId = req.plot.id
                    , budgetCoins = sModel.progress.coins
                    , existingBricks = req.existingBricks
                    , footprintStuds = ( req.plot.widthStuds, req.plot.depthStuds )
                    , maxHeightPlates = 24
                    }
                    req.existingDoc

            configured =
                build
                    |> Build.setMinSceneRadius plotWorldSceneRadius
                    |> Build.setHistory model.plotHistory
                    |> Build.setShareBase model.baseUrl
                    |> Build.setXboxConnected (Gamepad.isConnected pad)
                    |> Build.setFreeBuilding model.freeBuilding

            ( newFlattens, cleared ) =
                Build.consumeNewFlattens configured

            ( nextB1, nextB2, mappedCmd ) =
                if slot == 1 then
                    ( Just cleared, model.plotBuilder2, Cmd.map PlotBuildMsg1 buildCmd )

                else
                    ( model.plotBuilder1, Just cleared, Cmd.map PlotBuildMsg2 buildCmd )

            updatedSail =
                Sail.setBuildingFlags (nextB1 /= Nothing) (nextB2 /= Nothing) sModel
        in
        ( { model
            | plotBuilder1 = nextB1
            , plotBuilder2 = nextB2
            , sailModel = Just updatedSail
            , flattenQueue = model.flattenQueue ++ List.repeat newFlattens slot
            , loadError = Nothing
          }
        , mappedCmd
        )


applyPlotBuilderOutcome : Int -> Build.Model -> Cmd Build.Msg -> Build.Outcome -> Model -> ( Model, Cmd Msg )
applyPlotBuilderOutcome slot nextBuild buildCmd outcome model =
    let
        ( newFlattens, clearedBuild ) =
            Build.consumeNewFlattens nextBuild

        baseModel =
            { model
                | plotHistory = Build.history clearedBuild
                , flattenQueue = model.flattenQueue ++ List.repeat newFlattens slot
            }

        mapCmd =
            if slot == 1 then
                Cmd.map PlotBuildMsg1

            else
                Cmd.map PlotBuildMsg2

        setSlotBuild maybeB m =
            if slot == 1 then
                { m | plotBuilder1 = maybeB }

            else
                { m | plotBuilder2 = maybeB }

        syncBuildingFlags m =
            { m
                | sailModel =
                    Maybe.map (Sail.setBuildingFlags (m.plotBuilder1 /= Nothing) (m.plotBuilder2 /= Nothing)) m.sailModel
            }
    in
    case outcome of
        Build.Stay ->
            ( setSlotBuild (Just clearedBuild) baseModel |> syncBuildingFlags, mapCmd buildCmd )

        Build.Quit ->
            ( setSlotBuild Nothing baseModel |> syncBuildingFlags, mapCmd buildCmd )

        Build.Finished doc ->
            case ( clearedBuild.mode, baseModel.sailModel ) of
                ( Build.PlotMode plotCfg, Just sModel ) ->
                    let
                        maybePlot =
                            sModel.islandMeshes
                                |> List.concatMap .plots
                                |> List.filter (\p -> p.id == plotCfg.plotId)
                                |> List.head
                    in
                    case maybePlot of
                        Just plot ->
                            let
                                brickCount =
                                    Editor.brickCount doc

                                deltaCost =
                                    if baseModel.freeBuilding then
                                        0

                                    else
                                        brickCount - plotCfg.existingBricks

                                ldraw =
                                    Writer.writeDocument doc

                                built =
                                    { doc = doc
                                    , ldraw = ldraw
                                    , brickCount = brickCount
                                    }

                                propModel =
                                    BrickProps.buildWith (Render.propDetailOptions "dec:house:cottage") ldraw baseModel.partCache

                                progress =
                                    sModel.progress

                                updatedCoins =
                                    max 0 (progress.coins - deltaCost)

                                updatedSail =
                                    { sModel | progress = { progress | coins = updatedCoins } }
                                        |> Sail.applyBuiltPlot plot built propModel

                                needed =
                                    (BrickProps.progress ldraw baseModel.partCache).needed

                                afterSlot =
                                    setSlotBuild Nothing baseModel

                                withUpdatedOtherBudget =
                                    if slot == 1 then
                                        { afterSlot | plotBuilder2 = Maybe.map (Build.setPlotBudget updatedCoins) afterSlot.plotBuilder2 }

                                    else
                                        { afterSlot | plotBuilder1 = Maybe.map (Build.setPlotBudget updatedCoins) afterSlot.plotBuilder1 }
                            in
                            ( { withUpdatedOtherBudget
                                | sailModel = Just (Sail.setBuildingFlags (withUpdatedOtherBudget.plotBuilder1 /= Nothing) (withUpdatedOtherBudget.plotBuilder2 /= Nothing) updatedSail)
                                , viewMode = ViewSailing
                                , partCache = Resolve.markLoading needed baseModel.partCache
                              }
                            , Cmd.batch
                                [ mapCmd buildCmd
                                , PartLoading.fetchParts baseModel.resolver PartFetched needed
                                ]
                            )

                        Nothing ->
                            ( setSlotBuild Nothing baseModel |> syncBuildingFlags, mapCmd buildCmd )

                _ ->
                    ( setSlotBuild Nothing baseModel |> syncBuildingFlags, mapCmd buildCmd )


routePlotGeometry : Bool -> String -> Model -> ( Model, Cmd Msg )
routePlotGeometry ok payload model =
    let
        awaiting1 =
            model.plotBuilder1 |> Maybe.map Build.isAwaitingFlatten |> Maybe.withDefault False

        awaiting2 =
            model.plotBuilder2 |> Maybe.map Build.isAwaitingFlatten |> Maybe.withDefault False

        ( targetSlot, remainingQueue ) =
            if awaiting1 && not awaiting2 then
                ( Just 1, List.filter (\s -> s /= 1) model.flattenQueue )

            else if awaiting2 && not awaiting1 then
                ( Just 2, List.filter (\s -> s /= 2) model.flattenQueue )

            else
                case model.flattenQueue of
                    first :: rest ->
                        ( Just first, rest )

                    [] ->
                        if awaiting1 then
                            ( Just 1, [] )

                        else if awaiting2 then
                            ( Just 2, [] )

                        else
                            ( Nothing, [] )

        deliver slot build =
            let
                ( nextB, bCmd, outcome ) =
                    if ok then
                        Build.receiveGeometryFlattened payload build

                    else
                        Build.receiveGeometryFlattenFailed payload build
            in
            applyPlotBuilderOutcome slot nextB bCmd outcome { model | flattenQueue = remainingQueue }
    in
    case targetSlot of
        Just 1 ->
            case model.plotBuilder1 of
                Just b1 ->
                    deliver 1 b1

                Nothing ->
                    ( { model | flattenQueue = remainingQueue }, Cmd.none )

        Just 2 ->
            case model.plotBuilder2 of
                Just b2 ->
                    deliver 2 b2

                Nothing ->
                    ( { model | flattenQueue = remainingQueue }, Cmd.none )

        _ ->
            ( { model | flattenQueue = remainingQueue }, Cmd.none )


effectivePlayerTwoBoat : Model -> Boat
effectivePlayerTwoBoat model =
    Maybe.withDefault model.boat model.playerTwoBoat


attachHotSeat : Model -> Sail.SailModel -> Sail.SailModel
attachHotSeat model sail =
    let
        p1Synced =
            Sail.setGamepad (Gamepad.state model.gamepad) sail
                |> Sail.setFourthFraming model.fourthFraming

        p2Boat =
            effectivePlayerTwoBoat model
    in
    if model.playMode == Shipyard.HotSeatTwoPlayer then
        p1Synced
            |> Sail.enableHotSeat p2Boat
            |> Sail.setGamepad2 (Gamepad.state model.gamepad2)
            |> Sail.setCannons2 (Dict.get p2Boat.name model.meshes |> Maybe.map .cannons |> Maybe.withDefault [])
            |> Sail.setFourthFraming model.fourthFraming

    else
        p1Synced


{-| What the shipyard's editor button opens: the active slot's editable ship
or newest saved build.
-}
builderTarget : Model -> Maybe ( Editor.Base, Document )
builderTarget model =
    let
        defaultShipTarget =
            case model.draft of
                Just found ->
                    Just found

                Nothing ->
                    editableShip model
    in
    if model.playMode == Shipyard.HotSeatTwoPlayer && model.activeSlot == Shipyard.SlotPlayer2 then
        case model.playerTwoBoat of
            Just p2Boat ->
                if p2Boat.kind == CustomShip then
                    Dict.get p2Boat.name model.documents
                        |> Maybe.andThen (\doc -> Editor.baseOf doc |> Maybe.map (\base -> ( base, doc )))

                else
                    defaultShipTarget

            Nothing ->
                defaultShipTarget

    else
        defaultShipTarget


{-| Find the build the editor button resumes: the newest saved build, unless
the page was opened on a ship link that is not one of the saved builds (then
that ship is the one to edit). Worked out when the history or the link
changes, not on every frame, as it inflates the saved build link.
-}
refreshDraft : Model -> Model
refreshDraft model =
    let
        linkedElsewhere =
            case model.linkedShip of
                Just code ->
                    not (BuildHistory.member code model.buildHistory)

                Nothing ->
                    False
    in
    { model
        | draft =
            if linkedElsewhere then
                Nothing

            else
                BuildHistory.latest model.buildHistory
                    |> Maybe.andThen savedBuild
    }


{-| Whether a saved entry is a building (built on a plot's foundation), not a
ship on a starter hull.
-}
isBuildingEntry : BuildHistory.Entry -> Bool
isBuildingEntry entry =
    String.startsWith "plot-" entry.base


{-| A saved build and the hull it stands on (its saved hull, else the hull
the build holds), when its link still reads.
-}
savedBuild : BuildHistory.Entry -> Maybe ( Editor.Base, Document )
savedBuild entry =
    case Ingest.decodeShipInput Nothing entry.code of
        Ok decoded ->
            case List.filter (\b -> b.id == entry.base) Editor.bases |> List.head of
                Just base ->
                    Just ( base, decoded.document )

                Nothing ->
                    Editor.baseOf decoded.document |> Maybe.map (\base -> ( base, decoded.document ))

        Err _ ->
            Nothing


{-| A hull's name in the player's language.
-}
hullName : Language -> Editor.Base -> String
hullName lang base =
    case lang of
        Fi ->
            base.nameFi

        En ->
            base.nameEn


{-| A hull's name on its shipyard button: without the word "hull".
-}
shortHullName : Language -> Editor.Base -> String
shortHullName lang base =
    hullName lang base
        |> String.replace " Hull" ""
        |> String.replace " runko" ""


{-| "Your ship", when it is selected and stands on a starter hull, so the
editor can open it again.
-}
editableShip : Model -> Maybe ( Editor.Base, Document )
editableShip model =
    if model.boat.kind == CustomShip then
        Dict.get model.boat.name model.documents
            |> Maybe.andThen (\doc -> Editor.baseOf doc |> Maybe.map (\base -> ( base, doc )))

    else
        Nothing


{-| Fetch every part a boat, the island scenery or a course prop still needs,
and build the geometry of each model and prop whose parts are all in. Called at
start-up and after every fetched part.
-}
requestParts : Model -> ( Model, Cmd Msg )
requestParts model =
    let
        progress =
            model.documents
                |> Dict.filter (\name _ -> not (Dict.member name model.meshes))
                |> Dict.map (\_ doc -> ShipMesh.partProgress doc model.partCache)

        needed =
            Dict.values progress
                |> List.concatMap .needed
                |> PartLoading.uniqueNames

        ready name p =
            List.isEmpty p.needed && p.inFlight == 0 && not (Dict.member name model.meshes)

        built =
            Dict.foldl
                (\name p acc ->
                    if ready name p then
                        case Dict.get name model.documents of
                            Just doc ->
                                Dict.insert name (buildMesh name doc model) acc

                            Nothing ->
                                acc

                    else
                        acc
                )
                model.meshes
                progress

        scenery =
            BrickProps.refreshWith Render.propDetailOptions (Render.propSources model.course.map) (Resolve.markLoading needed model.partCache) model.props
    in
    ( { model
        | partCache = scenery.cache
        , meshes = built
        , props = scenery.props
      }
    , PartLoading.fetchParts model.resolver PartFetched (needed ++ scenery.fetch)
    )


compileBuiltPlots : Model -> Sail.SailModel -> ( Model, Sail.SailModel, Cmd Msg )
compileBuiltPlots model sail =
    if Dict.isEmpty sail.builtPlots then
        ( model, sail, Cmd.none )

    else
        let
            allPlots =
                List.concatMap .plots sail.islandMeshes

            ( nextSail, needed ) =
                Dict.foldl
                    (\plotId built ( accSail, accNeeded ) ->
                        case List.filter (\p -> p.id == plotId) allPlots |> List.head of
                            Just plot ->
                                let
                                    propModel =
                                        BrickProps.buildWith (Render.propDetailOptions "dec:house:cottage") built.ldraw model.partCache

                                    plotNeeded =
                                        (BrickProps.progress built.ldraw model.partCache).needed
                                in
                                ( Sail.applyBuiltPlot plot built propModel accSail
                                , accNeeded ++ plotNeeded
                                )

                            Nothing ->
                                ( accSail, accNeeded )
                    )
                    ( sail, [] )
                    sail.builtPlots

            uniqueNeeded =
                PartLoading.uniqueNames needed
        in
        ( { model | partCache = Resolve.markLoading uniqueNeeded model.partCache }
        , nextSail
        , PartLoading.fetchParts model.resolver PartFetched uniqueNeeded
        )


{-| Geometry of a boat or a piece of island scenery.
-}
buildMesh : String -> Document -> Model -> ShipMesh
buildMesh name doc model =
    if name == Scenery.key Scenery.pier then
        -- A harbour's pier can be smashed into its own parts.
        ShipMesh.buildScenery Scenery.metersPerLdu doc model.partCache
            |> ShipMesh.withParts doc model.partCache

    else if Scenery.isScenery name then
        ShipMesh.buildScenery Scenery.metersPerLdu doc model.partCache

    else
        ShipMesh.build (sailRule name doc model) doc model.partCache


sailRule : String -> Document -> Model -> Document.Placement -> Bool
sailRule name doc model =
    if String.startsWith "vehicle:" name || NpcShips.isNpcShip name then
        -- Another player's build, and the computer's frigates and sloops:
        -- the same rule as "Your ship" (flags and white bricks above the deck).
        Ingest.sailRule (Document.flattenedPlacements doc)

    else
        sailRuleForBoat name doc model


sailRuleForBoat : String -> Document -> Model -> Document.Placement -> Bool
sailRuleForBoat name doc model =
    let
        p2Custom =
            model.playerTwoBoat
                |> Maybe.andThen
                    (\p2Boat ->
                        if p2Boat.name == name then
                            Just p2Boat

                        else
                            Nothing
                    )

        boat =
            case p2Custom of
                Just p2Boat ->
                    p2Boat

                Nothing ->
                    case model.customShip of
                        Just ship ->
                            if ship.name == name then
                                ship

                            else
                                Boats.byName name

                        Nothing ->
                            Boats.byName name
    in
    case boat.sailColour of
        Just code ->
            ShipMesh.sailByColour code

        Nothing ->
            Ingest.sailRule (Document.flattenedPlacements doc)


{-| Brick loading progress of a boat, while it is not built yet.
-}
loadingOf : Model -> Boat -> Maybe { loaded : Int, total : Int }
loadingOf model boat =
    if Dict.member boat.name model.meshes then
        Nothing

    else
        Dict.get boat.name model.documents
            |> Maybe.map
                (\doc ->
                    let
                        p =
                            ShipMesh.partProgress doc model.partCache
                    in
                    { loaded = p.settled, total = p.total }
                )


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ GamePorts.viewportResized ViewportResized
        , GamePorts.multiplayerRoomStateChanged MultiplayerRoomChanged
        , GamePorts.multiplayerConnectionChanged MultiplayerConnectionChanged
        , GamePorts.multiplayerError MultiplayerError
        , GamePorts.multiplayerVehicleLoaded MultiplayerVehicleLoaded
        , GamePorts.tiltStatus TiltStatusChanged
        , GamePorts.gamepadState GamepadUpdated
        , GamePorts.fullscreenChanged FullscreenChanged
        , GamePorts.hashChanged HashChanged
        , GamePorts.qrCodeScanned QrCodeScanned
        , GamePorts.qrScannerError QrScannerError
        , Ports.buildHistoryLoaded BuildHistoryLoaded
        , Ports.plotHistoryLoaded PlotHistoryLoaded
        , Ports.difficultyLoaded DifficultyLoaded
        , Ports.musicMutedLoaded MusicMutedLoaded
        , Ports.safeModeChanged SafeModeChanged
        , GamePorts.qualityLoaded QualityLoaded
        , GamePorts.qualityModeLoaded QualityModeLoaded
        , GamePorts.qualityStepDown QualityStepDown
        , Ports.voyageSnapshotFound VoyageSnapshotFound
        , Ports.savedGameLoaded SavedGameLoaded
        , case ( model.builder, model.viewMode, model.sailModel ) of
            ( Just build, _, _ ) ->
                if Gamepad.isConnected model.gamepad then
                    Sub.batch
                        [ Sub.map BuildMsg (Build.subscriptions build)
                        , Browser.Events.onAnimationFrameDelta BuildTick
                        ]

                else
                    Sub.map BuildMsg (Build.subscriptions build)

            ( Nothing, ViewSailing, Just sModel ) ->
                Sub.batch
                    [ Sub.map SailMessage (Sail.subscriptions sModel)
                    , case model.plotBuilder1 of
                        Just b1 ->
                            Sub.map PlotBuildMsg1 (Build.subscriptionsEmbedded b1)

                        Nothing ->
                            Sub.none
                    , case model.plotBuilder2 of
                        Just b2 ->
                            Sub.map PlotBuildMsg2 (Build.subscriptionsEmbedded b2)

                        Nothing ->
                            Sub.none
                    , if model.plotBuilder1 /= Nothing || model.plotBuilder2 /= Nothing then
                        Sub.batch
                            [ GamePorts.geometryFlattened PlotGeometryFlattened
                            , GamePorts.geometryFlattenFailed PlotGeometryFlattenFailed
                            ]

                      else
                        Sub.none
                    ]

            _ ->
                Browser.Events.onAnimationFrameDelta ShipyardTick
        ]


{-| Minimum `sceneRadius` (in LDU) for an in-world plot builder so the
surrounding archipelago (`farPlane ≈ 50 000 LDU ≈ 1 750 m`) is never clipped.
-}
plotWorldSceneRadius : Float
plotWorldSceneRadius =
    20000.0


{-| Build the live archipelago WebGL backdrop function for a `Pages.Build` in
`PlotMode`, returning `Nothing` for `ShipMode` or when no voyage is active.
-}
plotBackdropFor : Model -> Maybe Sail.SailModel -> Build.Model -> Maybe (Camera -> Float -> List WebGL.Entity)
plotBackdropFor model maybeSail build =
    case ( maybeSail, Build.plotId build ) of
        ( Just sModel, Just activePlotId ) ->
            Sail.worldSceneForPlotBuilder sModel
                { meshFor = \name -> Dict.get name model.meshes
                , remoteShip = remoteShipFor model
                , props = model.props
                }
                activePlotId
                |> Maybe.map
                    (\( plot, worldScene ) ->
                        \builderCam aspect ->
                            let
                                worldCam =
                                    Render.plotCameraToWorld plot builderCam

                                w =
                                    max 1 build.width

                                h =
                                    max 1 (round (toFloat w / max 0.1 aspect))
                            in
                            Render.worldEntitiesWithClip
                                { eye = worldCam.eye
                                , target = worldCam.target
                                , aspect = aspect
                                , near = worldCam.near
                                , far = worldCam.far
                                }
                                worldScene
                                w
                                h
                    )

        _ ->
            Nothing


viewBuildInWorld : Model -> Maybe Sail.SailModel -> Bool -> Build.Model -> Html Build.Msg
viewBuildInWorld model maybeSail xboxConnected build =
    let
        configured =
            Build.setXboxConnected xboxConnected build
    in
    case plotBackdropFor model maybeSail configured of
        Just backdrop ->
            Build.viewWithBackdrop backdrop configured

        Nothing ->
            Build.view configured


view : Model -> Html Msg
view model =
    case ( model.builder, model.viewMode, model.sailModel ) of
        ( Just build, _, maybeSail ) ->
            div [ Attr.class "fixed inset-0" ]
                [ Html.map BuildMsg (viewBuildInWorld model maybeSail (Gamepad.isConnected model.gamepad) build) ]

        ( Nothing, ViewSailing, Just sModel ) ->
            Sail.viewSailWithBuilders sModel
                { onReturnToShipyard = Sail.ReturnToShipyard
                , onRestartCourse = Sail.RestartCourse
                , onNewMap = Sail.NewMap
                , meshFor = \name -> Dict.get name model.meshes
                , remoteShip = remoteShipFor model
                , props = model.props
                }
                { p1Builder =
                    Maybe.map
                        (viewBuildInWorld model (Just sModel) (Gamepad.isConnected model.gamepad)
                            >> Html.map PlotBuildMsg1
                        )
                        model.plotBuilder1
                , p2Builder =
                    Maybe.map
                        (viewBuildInWorld model (Just sModel) (Gamepad.isConnected model.gamepad2)
                            >> Html.map PlotBuildMsg2
                        )
                        model.plotBuilder2
                , mapSail = SailMessage
                }

        _ ->
            let
                p2Boat =
                    effectivePlayerTwoBoat model

                heroBoat =
                    if model.playMode == Shipyard.HotSeatTwoPlayer && model.activeSlot == Shipyard.SlotPlayer2 then
                        p2Boat

                    else
                        model.boat
            in
            Shipyard.viewShipyard
                { boat = heroBoat
                , mesh = Dict.get heroBoat.name model.meshes
                , loading = loadingOf model heroBoat
                , loadError = model.loadError
                , course = model.course
                , chart = model.chart
                , time = model.shipyardTime
                , audioMuted = model.audioMuted
                , viewportWidth = model.viewportWidth
                , viewportHeight = model.viewportHeight
                , roomCode = model.roomCodeInput
                , language = model.language
                , hulls = List.map (\b -> { id = b.id, name = shortHullName model.language b }) Editor.bases
                , canEditShip = builderTarget model /= Nothing
                , selection = model.selection
                , difficulty = model.difficulty
                , seedText = model.seedText
                , seedEditing = model.seedEditing
                , hasSavedGame = model.savedGame /= Nothing
                , motionPaused = model.shipyardMotionPaused
                , helpOpen = model.shipyardHelpOpen
                , playMode = model.playMode
                , activeSlot = model.activeSlot
                , playerOneName = SailsI18n.boatName model.language model.boat.name
                , playerTwoName = SailsI18n.boatName model.language p2Boat.name
                , fourthFraming = model.fourthFraming
                , pvpShooting = model.pvpShooting
                , dynamicSplit = model.dynamicSplit
                , unsinkableHull = model.unsinkableHull
                , freeBuilding = model.freeBuilding
                , qualityMode = model.qualityMode
                , effectiveQuality = effectiveQuality model
                , musicMuted = model.musicMuted
                , isFullscreen = model.isFullscreen
                , xboxConnected = Gamepad.isConnected model.gamepad
                , xboxFocus = Just model.shipyardFocus
                , actions =
                    { onStartSailing = StartSailing
                    , onContinueSavedGame = ContinueSavedGame
                    , onDeleteSavedGame = DeleteSavedGame
                    , onJoinMultiplayer = JoinMultiplayer
                    , onRoomCodeChanged = RoomCodeChanged
                    , onScanRoomCode = ScanRoomCode
                    , onToggleMute = ToggleMute
                    , onStartBuild = StartBuild
                    , onEditShip = EditShip
                    , onPickBiome = PickBiome
                    , onPickSeason = PickSeason
                    , onPickWeather = PickWeather
                    , onPickDifficulty = PickDifficulty
                    , onEditSeed = EditSeed
                    , onSeedInput = SeedTyped
                    , onCommitSeed = CommitSeed
                    , onCopyMapLink = CopyMapLink
                    , onKeepFocus = NoOp
                    , onToggleMotion = ToggleShipyardMotion
                    , onToggleHelp = ToggleShipyardHelp
                    , onSetPlayMode = SetPlayMode
                    , onSelectPlayerSlot = SelectPlayerSlot
                    , onToggleFourthFraming = ToggleFourthFraming
                    , onTogglePvpShooting = TogglePvpShooting
                    , onToggleDynamicSplit = ToggleDynamicSplit
                    , onToggleUnsinkableHull = ToggleUnsinkableHull
                    , onToggleFreeBuilding = ToggleFreeBuilding
                    , onCycleQualityMode = CycleQualityMode
                    , onToggleMusic = ToggleMusic
                    , onToggleFullscreen = ToggleFullscreen
                    }
                }
