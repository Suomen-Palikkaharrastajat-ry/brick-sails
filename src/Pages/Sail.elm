module Pages.Sail exposing
    ( BuiltPlot
    , PlotBuildRequest
    , SailModel
    , SailMsg(..)
    , applyBuiltPlot
    , captureSnapshot
    , ensureRenderMeshes
    , graphicsGaveUp
    , initSail
    , multiplayerTelemetry
    , restoreSnapshot
    , setDifficulty
    , setGamepad
    , setMusicMuted
    , setQuality
    , setSafeMode
    , setShareBase
    , stepDownQuality
    , subscriptions
    , update
    , viewSail
    )

{-| The voyage: a 3-2-1 start, then dock at the harbours in order while a
follow camera keeps the boat and the next harbour on screen. Cannons lob a ball
at the nearest ship in range (a pirate, the ghost ship or a rival); sinking a
pirate wins coins (`Sails.Coins`).

How many other ships sail the sea, and whether they are hostile, is the
menu's sea setting (`setDifficulty`, `Sails.Difficulty`): the hostile ships
(`pirates`) board, fire and can be sunk; the peaceful ones (`traffic`) only
sail their circles, and the boat bumps off them. A peaceful ship can be shot
and sunk too, after as many hits as a pirate (`Pirates.hitsToSink`), and
comes back as a pirate does (`Pirates.respawnSeconds`), but sinking it costs
coins (`Coins.peacefulSunk`) and it does not count as a ship sunk; it never fires back. The cannons aim at it
only as they aim at a building: with no hostile ship in range, when it is the
nearest target. As with the pirates, each seat sinks its own: nothing of it
is sent to the room. The coin target counts only the hostile ships to sink
(`coinTarget`), and the setting holds through a restart and the room host's
start.

In an online room the players are one crew (`Sails.Crew`): the host's start
puts every ship, the host's too, back on the start line, cannons never aim at
or hit a crewmate, and the voyage is done when the whole crew is in port. The
crew clock (`crewClock`) runs from the room's start; each ship tells the crew
the clock it moored at (`moorings`, by slot), and the crew's shared time
(`crewTime`) is the latest of them once the whole crew is in port.

The land party (`Sails.LandParty`) is local only: in a room, crewmates see
this ship lying at anchor while its party is ashore, but never the party
itself, its pirate band or its X marks. The room's telemetry
(`multiplayerTelemetry`) has a fixed shape, one ship per player, so it
keeps sending the anchored ship; and the land treasure and pirates sunk
are already counted per player, so nothing of a landing needs sharing.

In a room the race shows the same minimal HUD as alone (`Sails.HUD`), with
one more icon button that shows the room's QR code: the room link
(`#room=<code>` on `shareBase`, the page address without its query string, so the
copy-link button's link differs only by a `?lang=` style query) with
the room code printed large under it. The room code is shown nowhere else.
Besides it, only the host's start button (in the lobby and once the whole
crew is in port) and the lobby's seat roster (while the room waits) show,
and neither while the QR dialog is open.

-}

import Browser.Dom as Dom
import Browser.Events
import Dict exposing (Dict)
import Game.BrickProps as BrickProps
import Game.FrameGuard as FrameGuard exposing (FrameGuard)
import Game.Gamepad as Gamepad
import Game.GraphicsLoss as GraphicsLoss exposing (Graphics)
import Game.Multiplayer as Multiplayer exposing (Role(..), RoomState, RoomStatus(..))
import Game.Ports as GamePorts
import Html exposing (Html, button, div, span, text)
import Html.Attributes as Attr
import Html.Events exposing (on, onClick)
import Html.Keyed as Keyed
import I18n exposing (Language)
import Json.Decode as Decode
import LDraw.Document as Document exposing (Document)
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Ports
import Sails.Archipelago as Archipelago
import Sails.CameraRig as CameraRig exposing (Follow)
import Sails.CannonPick as CannonPick
import Sails.Coins as Coins exposing (FlyingCoin)
import Sails.Crew as Crew
import Sails.DamageMarks as DamageMarks
import Sails.Difficulty as Difficulty exposing (Difficulty)
import Sails.Editor as Editor
import Sails.GhostShip as GhostShip exposing (GhostShip)
import Sails.HUD as HUD exposing (Side(..))
import Sails.Harbours as Harbours
import Sails.Hull as Hull exposing (Hull)
import Sails.I18n as T
import Sails.IslandDressing as IslandDressing
import Sails.IslandMesh as IslandMesh
import Sails.LandParty as LandParty exposing (Party(..), Stage(..))
import Sails.NpcShips as NpcShips
import Sails.Physics as Physics
import Sails.Pirates as Pirates exposing (Pirate)
import Sails.QrShare as QrShare
import Sails.Quality as Quality exposing (QualityTier(..))
import Sails.Render as Render exposing (RenderBoat)
import Sails.Scenery as Scenery
import Sails.ShipMesh exposing (Muzzle, ShipMesh)
import Sails.Sound as Sound exposing (Sound)
import Sails.Structures as Structures
import Sails.TiltPitch as TiltPitch
import Sails.Trading as Trading
import Sails.Types
    exposing
        ( Boat
        , Cannonball
        , CombatImpact
        , Course
        , CourseProgress
        , Faction(..)
        , SailingState
        , StandardState(..)
        , Waypoint
        , standardForCarrier
        )
import Sails.VoyageSnapshot exposing (VoyageSnapshot)
import Sails.Weather as Weather exposing (Weather)
import Sails.World as World
import Sails.Wreck as Wreck
import Task


type alias SailModel =
    { boat : Boat
    , course : Course
    , state : SailingState
    , progress : CourseProgress
    , follow : Follow
    , simTime : Float
    , audioMuted : Bool
    , musicMuted : Bool
    , multiplayer : Maybe RoomState
    , cannonballs : List Cannonball
    , impacts : List CombatImpact
    , cannonCooldown : Float
    , nextCannonId : Int
    , keyLeft : Bool
    , keyRight : Bool
    , touchLeft : Bool
    , touchRight : Bool
    , -- The land party's walk, held while it is ashore: W / Up and S / Down
      -- (`keyWalkForward`, `keyWalkBack`) and the HUD's Walk button
      -- (`touchWalk`).
      keyWalkForward : Bool
    , keyWalkBack : Bool
    , touchWalk : Bool
    , tiltSteer : Float
    , gamepad : Gamepad.State
    , sailLevel : Int
    , weather : Weather
    , run : Int
    , tilt : { available : Bool, enabled : Bool }
    , tiltPitch : TiltPitch.Pitch
    , toast : Maybe ( String, Float )
    , viewportWidth : Int
    , viewportHeight : Int
    , hull : Hull
    , rockTimer : Float
    , seaStrain : Float
    , debris : List Wreck.Piece
    , flyingCoins : List FlyingCoin
    , -- How hostile the sea is (`setDifficulty`, `Sails.Difficulty`):
      -- it decides `pirates`, `traffic` and whether the ghost ship rises.
      difficulty : Difficulty
    , pirates : List Pirate
    , -- The peaceful ships (`Sails.Pirates.fleetWith`): they patrol and the
      -- boat bumps off them, but they never fire or board. The player's
      -- balls can sink them (their hits in `pirateHits`, by slot), for no
      -- coins. Empty on the default sea.
      traffic : List Pirate
    , -- The peaceful ships sunk (by id) and when each may sail again, as
      -- `piratesSunk` and `pirateRespawnAt` for the pirates.
      trafficSunk : List Int
    , trafficRespawnAt : Dict Int Float
    , piratesSunk : List Int
    , pirateHits : Dict Int Int
    , pirateRespawnAt : Dict Int Float
    , pirateCooldown : Float
    , pirateGuns : Dict Int Float
    , touchShoot : Bool
    , language : Language
    , crewClock : Float
    , remoteCrews : Dict Int LandParty.Shore
    , playerFaction : Faction
    , standards : List StandardState
    , ghostShip : GhostShip
    , anchored : Bool
    , showHelp : Bool
    , -- The room QR dialog of the HUD is open (`ToggleRoomQr`).
      showRoomQr : Bool
    , -- The page the room link opens (`setShareBase`).
      shareBase : String
    , combatTurnTarget : Maybe Float
    , islandMeshes : IslandMesh.CourseMesh
    , cannons : List Muzzle
    , -- Cannon ball hits each harbour's pier has taken (`Sails.Harbours`);
      -- a smashed pier stays smashed until the course is sailed again.
      harbourDamage : Harbours.Damage
    , -- The buildings and town piers that can be shot down, and what has
      -- befallen them (`Sails.Structures`); fresh when the course is sailed
      -- again.
      structures : Structures.State
    , -- Durability bars over the structures and ships just hit
      -- (`Sails.DamageMarks`).
      damageMarks : DamageMarks.Pool
    , -- The canvas resolution guard (`Sails.FrameGuard`): drawing only, it
      -- lowers the 3D canvas resolution while frames stay slow.
      frameGuard : FrameGuard
    , -- The 3D canvas's WebGL context (`GraphicsLost`, `GraphicsRestored`):
      -- while `lost`, the voyage waits and the HUD says the graphics are
      -- being restored; `generation` keys the canvas, so a restored context
      -- gets a fresh canvas that uploads every mesh again. While lost, the
      -- `Tick`s add up in `lostMs`; past `graphicsRetryMs` the canvas is
      -- recreated (`generation`) up to `graphicsMaxRetries` times (`retries`),
      -- then the player is offered the way out (`graphicsGaveUp`).
      graphics : Graphics
    , -- The land party (`Sails.LandParty`): on board, or ashore on an
      -- island while the ship lies at anchor; back on board for every new
      -- start and when the ship is wrecked. Local only: the room sees the
      -- ship at anchor, never the party (`multiplayerTelemetry`).
      landParty : Party
    , -- The X marks of the land treasure (`LandParty.landTreasures`), one
      -- per island that is not a skerry, the same on every seat and run.
      landTreasures : List LandParty.LandTreasure
    , -- Precomputed pier footprints for every harbour (`Harbours.footprints`),
      -- cached once per voyage so `Tick` does not recompute island brick grids.
      harbourFootprints : List ( Int, Harbours.Footprint )
    , -- The pirate band after the land party (`LandParty.Band`): a fresh
      -- one (its clock at 0, nobody ashore) on every landing, `Nothing`
      -- while the party is aboard, so it goes on every new start, wreck
      -- and boarding, and at most one band lands per visit.
      band : Maybe LandParty.Band
    , trading : Trading.TradingState
    , tradeOpen : Bool
    , builtPlots : Dict String BuiltPlot
    , quality : QualityTier
    , frameMonitor : Quality.FrameMonitor
    }


{-| A player-built building on an island plot.
-}
type alias BuiltPlot =
    { doc : Document
    , ldraw : String
    , brickCount : Int
    }


{-| Payload emitted when the player opens the plot builder for a nearby plot.
-}
type alias PlotBuildRequest =
    { plot : IslandDressing.PlotPlan
    , existingDoc : Maybe Document
    , existingBricks : Int
    }


{-| The context stayed lost through every retry (`Game.GraphicsLoss.gaveUp`).
-}
graphicsGaveUp : Graphics -> Bool
graphicsGaveUp =
    GraphicsLoss.gaveUp


type SailMsg
    = Tick Float
    | KeyDown String
    | KeyUp String
    | Steer Side Bool
    | TiltSteer Float
    | TiltOrientation { available : Bool, gamma : Float, beta : Float }
    | GamepadInput Gamepad.State Gamepad.Edges
    | VisibilityChanged Browser.Events.Visibility
    | WindowBlurred
    | FireCannons
    | PointerFire { x : Float, y : Float, pointerType : String }
    | RaiseSail
    | LowerSail
    | ToggleMute
    | ToggleMusic
    | ToggleHelp
    | ToggleRoomQr
    | ReturnToShipyard
    | RestartCourse
    | NewMap
    | CopyShareUrl
    | UpdateMultiplayerRoom RoomState
    | DropAnchor
    | GraphicsLost
    | GraphicsRestored
    | LandParty
    | ReturnToShip
    | Walk Bool
    | FocusSettled
    | OpenTrade
    | CloseTrade
    | ConfirmDefaultTrade
    | BuyGood Trading.Good
    | SellGood Trading.Good
    | BuildPlot
    | OpenPlotBuilder PlotBuildRequest


{-| Radius (m) the boat bumps off another player's ship or the ghost ship
at (plus its own, `Physics.boatRadius`); pirates have one per kind
(`Pirates.collisionRadius`).
-}
shipBumpRadius : Float
shipBumpRadius =
    2.3


{-| How close (m) a cannon ball must come to another player's ship or the
ghost ship to hit it; pirates have one per kind (`Pirates.hitRadius`).
-}
shipHitRadius : Float
shipHitRadius =
    2.6


{-| The key of a ship's durability bar (`Sails.DamageMarks`), by its slot:
a pirate's (`Pirates.shipSlot`), the ghost ship's, another player's or the
player's own.
-}
shipMarkKey : Int -> String
shipMarkKey slot =
    "ship:" ++ String.fromInt slot


{-| Where a ship's bar shows when it is hit, before the view lifts it to the
top of the ship's drawn model (`shipMarksFollow`): over a ship about five of
its hit radii tall (the built-in frigate and sloop stand 13 to 15 m; this is
also where a sunk pirate's bar stays).
-}
shipMarkAt : Float -> Vec3 -> Vec3
shipMarkAt radius position =
    DamageMarks.overTop (5 * radius) position


{-| A durability bar (`Sails.DamageMarks`) over each ship the cannons hit
this frame, like those over the docks and buildings: a pirate's hits left of
`Pirates.hitsToSink`, the ghost ship's none of one (a hit banishes it), the
player's own hull (`Hull.percent`, after `Physics.checkBoatHits`), and a hit
flash over another player's ship, whose hull lives in their own game.
-}
shipDamageMarks :
    { pirates : List ( Pirate, SailingState )
    , pirateHits : Dict Int Int
    , ghost : GhostShip
    , remotes : List Multiplayer.RemotePlayer
    , slotsHit : List Int
    , ownSlot : Int
    , ownPosition : Vec3
    , ownHit : Bool
    , ownHull : Hull
    }
    -> DamageMarks.Pool
    -> DamageMarks.Pool
shipDamageMarks args pool0 =
    let
        markShip slot pool =
            case List.filter (\( p, _ ) -> Pirates.shipSlot p.id == slot) args.pirates of
                ( p, ps ) :: _ ->
                    DamageMarks.hit (shipMarkKey slot)
                        (shipMarkAt (Pirates.hitRadius p.kind) ps.position)
                        (Pirates.hitsToSink - (Dict.get slot args.pirateHits |> Maybe.withDefault 0))
                        Pirates.hitsToSink
                        pool

                [] ->
                    if slot == GhostShip.ghostShipSlot then
                        if GhostShip.canTarget args.ghost then
                            DamageMarks.hit (shipMarkKey slot) (shipMarkAt shipHitRadius args.ghost.state.position) 0 1 pool

                        else
                            pool

                    else
                        case List.filter (\rp -> rp.slot == slot) args.remotes of
                            rp :: _ ->
                                DamageMarks.hitFlash (shipMarkKey slot) (shipMarkAt shipHitRadius rp.position) pool

                            [] ->
                                pool

        withShips =
            List.foldl markShip pool0 (dedupeInts args.slotsHit)
    in
    if args.ownHit then
        DamageMarks.hit (shipMarkKey args.ownSlot)
            (shipMarkAt shipHitRadius args.ownPosition)
            (if Hull.wrecked args.ownHull then
                0

             else
                Hull.percent args.ownHull
            )
            100
            withShips

    else
        withShips


dedupeInts : List Int -> List Int
dedupeInts xs =
    List.foldr
        (\x acc ->
            if List.member x acc then
                acc

            else
                x :: acc
        )
        []
        xs


{-| Each frame the ships' bars move with their ships, to the top of the
ship as drawn (`ShipMesh.heightMeters` at its scale), or lower and in front
of its sails where the camera `cam` sees it (`DamageMarks.inSight`): the
boats of the scene by slot. A bar whose ship is not drawn (sunk, banished)
stays where it was.
-}
shipMarksFollow : { eye : Vec3, target : Vec3 } -> List ( Int, RenderBoat ) -> DamageMarks.Pool -> DamageMarks.Pool
shipMarksFollow cam boats =
    DamageMarks.follow
        (\key ->
            boats
                |> List.filter (\( slot, _ ) -> shipMarkKey slot == key)
                |> List.head
                |> Maybe.map
                    (\( _, rb ) ->
                        case rb.mesh of
                            Just mesh ->
                                DamageMarks.inSight cam (rb.scale * mesh.lengthMeters / 2 + 0.5) (rb.scale * mesh.heightMeters) rb.state.position

                            Nothing ->
                                DamageMarks.inSight cam (shipHitRadius + 0.5) (5 * shipHitRadius) rb.state.position
                    )
        )


cannonReload : Float
cannonReload =
    0.8


{-| How far (m) from the boat, measured across the water
(`Physics.horizontalDistance`), a battle the boat is not part of is still
heard: a pirate volley, or a ball from a pirate or another player striking
a building, toppling it or splashing down. Further off it is silent, so
fights far off-screen do not drum on. The boat's own shots are always
heard. A pirate fires at the boat only within `Pirates.reach`, well inside
this.
-}
combatHearingRange : Float
combatHearingRange =
    60


{-| Whether `position` is within `combatHearingRange` of the boat at `boat`.
-}
withinEarshot : Vec3 -> Vec3 -> Bool
withinEarshot boat position =
    Physics.horizontalDistance boat position <= combatHearingRange


initSail :
    Language
    -> Boat
    -> Course
    -> Bool
    -> Maybe RoomState
    -> { available : Bool, enabled : Bool }
    -> Int
    -> Int
    -> SailModel
initSail =
    initSailWith Nothing


isMobileViewport : { a | available : Bool } -> Int -> Bool
isMobileViewport tilt width =
    tilt.available || width <= 900


initSailWith :
    Maybe IslandMesh.CourseMesh
    -> Language
    -> Boat
    -> Course
    -> Bool
    -> Maybe RoomState
    -> { available : Bool, enabled : Bool }
    -> Int
    -> Int
    -> SailModel
initSailWith cachedIslands language boat baseCourse audioMuted maybeMulti tilt width height =
    let
        course =
            routeCourse maybeMulti baseCourse

        islandMeshes =
            Maybe.withDefault (IslandMesh.forCourse course) cachedIslands

        state =
            Physics.initSailingState course

        follow =
            CameraRig.initFollow state.position state.heading
    in
    { boat = boat
    , course = course
    , state = state
    , progress = Physics.initProgress course
    , follow = follow
    , simTime = 0
    , audioMuted = audioMuted
    , musicMuted = False
    , multiplayer = maybeMulti
    , cannonballs = []
    , impacts = []
    , cannonCooldown = 0
    , nextCannonId = 1
    , keyLeft = False
    , keyRight = False
    , touchLeft = False
    , touchRight = False
    , keyWalkForward = False
    , keyWalkBack = False
    , touchWalk = False
    , tiltSteer = 0
    , gamepad = Gamepad.empty
    , tiltPitch = TiltPitch.init
    , sailLevel = Physics.defaultSailLevel
    , weather = Weather.init (World.weatherProfile course.map) (weatherSeed course maybeMulti 0)
    , run = 0
    , tilt = tilt
    , toast = Nothing
    , viewportWidth = width
    , viewportHeight = height
    , hull = Hull.fresh
    , rockTimer = 0
    , seaStrain = 0
    , debris = []
    , flyingCoins = []
    , difficulty = Difficulty.default
    , pirates = Pirates.fleet (pirateSeed course maybeMulti 0) course
    , traffic = []
    , trafficSunk = []
    , trafficRespawnAt = Dict.empty
    , piratesSunk = []
    , pirateHits = Dict.empty
    , pirateRespawnAt = Dict.empty
    , pirateCooldown = 0
    , pirateGuns = Dict.empty
    , touchShoot = False
    , language = language
    , crewClock = 0
    , remoteCrews = Dict.empty
    , playerFaction =
        maybeMulti
            |> Maybe.map (\r -> Physics.factionForSlot r.mySlot)
            |> Maybe.withDefault Pirates
    , standards = Physics.initStandards
    , ghostShip = GhostShip.init course
    , anchored = False
    , showHelp = False
    , showRoomQr = False
    , shareBase = QrShare.defaultShareBase
    , combatTurnTarget = Nothing
    , islandMeshes = islandMeshes
    , cannons = []
    , harbourDamage = Dict.empty
    , structures = Structures.init course islandMeshes
    , damageMarks = DamageMarks.empty
    , frameGuard =
        FrameGuard.limit
            (Quality.settings
                (Quality.initialTier
                    { safeMode = False
                    , isMobile = isMobileViewport tilt width
                    , detected = Nothing
                    }
                )
            ).renderScaleCeiling
            FrameGuard.init
    , graphics = GraphicsLoss.init
    , landParty = LandParty.aboard
    , landTreasures = LandParty.landTreasures islandMeshes
    , harbourFootprints = Harbours.footprints course
    , band = Nothing
    , trading = Trading.empty
    , tradeOpen = False
    , builtPlots = Dict.empty
    , quality =
        Quality.initialTier
            { safeMode = False
            , isMobile = isMobileViewport tilt width
            , detected = Nothing
            }
    , frameMonitor = Quality.initMonitor
    }


{-| The voyage as a snapshot (`Sails.VoyageSnapshot`), so that a browser crash
can resume it (`restoreSnapshot`). Nothing when the voyage is not running
normally: the hull is wrecked or the boat sails in a multiplayer room.
-}
captureSnapshot : SailModel -> Maybe VoyageSnapshot
captureSnapshot model =
    if Hull.wrecked model.hull || model.multiplayer /= Nothing then
        Nothing

    else
        let
            position =
                Vec3.toRecord model.state.position
        in
        Just
            { courseId = model.course.id
            , simTime = model.simTime
            , x = position.x
            , y = position.y
            , z = position.z
            , heading = model.state.heading
            , speed = model.state.speed
            , hullHealth = model.hull.health
            , sailLevel = model.sailLevel
            , anchored = model.anchored
            , harboursVisited = model.progress.harboursVisited
            , elapsedSeconds = model.progress.elapsedSeconds
            , treasureFound = model.progress.treasureFound
            , shipsSunk = model.progress.shipsSunk
            , coins = model.progress.coins
            , difficulty = model.difficulty
            , builtPlots =
                model.builtPlots
                    |> Dict.toList
                    |> List.map (\( plotId, bp ) -> { plotId = plotId, ldraw = bp.ldraw })
            , trading = model.trading
            }


{-| Put a saved voyage (`captureSnapshot`) onto a voyage that has just started
on the same course (`initSail`). The boat's position, heading, speed, hull,
sail, anchor, clock and progress come from the snapshot, with the values
clamped to the ranges the game uses: the sail level to `Physics.sailLevels`,
the hull health to `Hull.maxHealth`.
A snapshot of another course leaves the model as it is. The pirates, the
meshes and the camera are not part of the snapshot and stay as they are, and
so does the sea, unless the snapshot names another difficulty (`setDifficulty`).
The buildings shot down are not saved either and stand again, except where
the player built on the plot one left (`Structures.ruinPlot`): that building
is down again (`Structures.razeForPlots`), so the saved one has its plot
(`Main` builds them onto their plots after this).
-}
restoreSnapshot : VoyageSnapshot -> SailModel -> SailModel
restoreSnapshot snapshot model =
    if snapshot.courseId /= model.course.id then
        model

    else
        let
            level =
                clamp 0 (List.length Physics.sailLevels - 1) snapshot.sailLevel

            state =
                model.state

            progress =
                model.progress

            hull =
                model.hull

            restored =
                { model
                    | simTime = max 0 snapshot.simTime
                    , state =
                        { state
                            | position = vec3 snapshot.x snapshot.y snapshot.z
                            , heading = snapshot.heading
                            , speed = clamp 0 model.boat.topSpeed snapshot.speed
                            , sail = Tuple.second (Physics.sailLevel level)
                        }
                    , sailLevel = level
                    , hull = { hull | health = clamp 0 Hull.maxHealth snapshot.hullHealth }
                    , anchored = snapshot.anchored
                    , progress =
                        { progress
                            | harboursVisited = snapshot.harboursVisited
                            , elapsedSeconds = max 0 snapshot.elapsedSeconds
                            , treasureFound = snapshot.treasureFound
                            , shipsSunk = max 0 snapshot.shipsSunk
                            , coins = max 0 snapshot.coins
                        }
                    , trading = snapshot.trading
                    , builtPlots =
                        snapshot.builtPlots
                            |> List.map
                                (\bp ->
                                    let
                                        doc =
                                            Document.parse bp.ldraw
                                    in
                                    ( bp.plotId
                                    , { doc = doc
                                      , ldraw = bp.ldraw
                                      , brickCount = Editor.brickCount doc
                                      }
                                    )
                                )
                            |> Dict.fromList
                }
                    |> withRuinPlots

            withRuinPlots m =
                let
                    structures =
                        Structures.razeForPlots (World.islandPalette m.course.map) m.islandMeshes (Dict.keys m.builtPlots) m.structures
                in
                if List.length structures.fallen == List.length m.structures.fallen then
                    m

                else
                    { m
                        | structures = structures
                        , islandMeshes = Structures.islandsFor structures m.islandMeshes
                    }
        in
        if snapshot.difficulty == model.difficulty then
            restored

        else
            setDifficulty snapshot.difficulty restored


{-| The page the room link of the HUD's room QR code opens (`Main` sets the
page's own address; any hash of it is dropped, see `Sails.QrShare.shareUrl`).
-}
setShareBase : String -> SailModel -> SailModel
setShareBase base model =
    { model | shareBase = base }


{-| The safe mode after a crash (`crash-guard.js` in `main.js`, through
`Main`): the 3D canvas is drawn at `FrameGuard.safeModeScale` at most, for
the whole voyage and its restarts. `False` leaves the voyage as it is.
-}
setSafeMode : Bool -> SailModel -> SailModel
setSafeMode on model =
    if on then
        setQuality Low model

    else
        model


{-| Apply an explicit quality tier (`High`, `Balanced`, `Low`) and clamp the
canvas scale ceiling to match.
-}
setQuality : QualityTier -> SailModel -> SailModel
setQuality tier model =
    let
        ceiling =
            (Quality.settings tier).renderScaleCeiling
    in
    { model
        | quality = tier
        , frameGuard = FrameGuard.limit ceiling model.frameGuard
    }


{-| Step graphics quality down one tier (e.g. from JS heap/mesh pressure or
frame hitches) and notify `main.js` if the tier changed.
-}
stepDownQuality : SailModel -> ( SailModel, Cmd msg )
stepDownQuality model =
    let
        nextTier =
            Quality.stepDown model.quality
    in
    if nextTier /= model.quality then
        ( setQuality nextTier model
        , Ports.qualityTierChanged (Quality.toString nextTier)
        )

    else
        ( model, Cmd.none )


{-| The music's mute, handed in from the page (`Main`, saved per viewer). It
keeps across restarts of the same voyage.
-}
setMusicMuted : Bool -> SailModel -> SailModel
setMusicMuted muted model =
    { model | musicMuted = muted }


{-| How hostile the voyage's sea is (`Sails.Difficulty`, picked in the
shipyard menu): sets its hostile ships, its peaceful ones and whether the
ghost ship can rise, for this run and every restart. A voyage starts on
`Sails.Difficulty.default`, the full hostile fleet, which this leaves as it
is.
-}
setDifficulty : Difficulty -> SailModel -> SailModel
setDifficulty difficulty model =
    withSea model.run { model | difficulty = difficulty }


{-| The ships of the voyage's sea for run `run` (see `setDifficulty`): the
fleet of the run's seed split into hostile and peaceful ships by the sea's
`Sails.Difficulty.fleetConfig`, and the ghost ship dormant, or banished
from the start on a sea without it.
-}
withSea : Int -> SailModel -> SailModel
withSea run model =
    let
        config =
            Difficulty.fleetConfig model.difficulty

        ships =
            Pirates.fleetWith config (pirateSeed model.course model.multiplayer run) model.course

        ghost =
            GhostShip.init model.course
    in
    { model
        | pirates = ships.hostile
        , traffic = ships.peaceful
        , ghostShip =
            if config.ghostShip then
                ghost

            else
                { ghost | banished = True }
    }


{-| The hash of a room's invitation link, as the copy-link button shares it
and `runtime/game-runtime.js` joins it.
-}
roomHash : String -> String
roomHash code =
    "#room=" ++ code


{-| The course with this player's harbour order (`Archipelago.courseFor`
on the course's map): in a room, the order of the player's own seat, so
each boat calls at the same harbours in its own order; alone, always the
first order, so personal bests stay comparable.

The other boats in a room report their progress as the share of their
harbours docked at, which means the same whatever their order.

-}
routeCourse : Maybe RoomState -> Course -> Course
routeCourse room course =
    Archipelago.courseFor (Archipelago.generate course.map) (room |> Maybe.map (\r -> r.mySlot - 1) |> Maybe.withDefault 0)


{-| Seed of the race's pirates (`Sails.Pirates.fleet`): as the weather's,
the room's in a room, else new for each run of the course.
-}
pirateSeed : Course -> Maybe RoomState -> Int -> Int
pirateSeed course room run =
    weatherSeed course room run * 7 + 3


{-| Seed of the race's weather. In a room every player gets the room's
weather; alone, each new run of the course gets new weather.
-}
weatherSeed : Course -> Maybe RoomState -> Int -> Int
weatherSeed course room run =
    case room of
        Just r ->
            Weather.seedFrom (course.id ++ "#" ++ r.roomId)

        Nothing ->
            Weather.seedFrom (course.id ++ "/" ++ String.fromInt run)


releaseControls : SailModel -> SailModel
releaseControls model =
    { model
        | keyLeft = False
        , keyRight = False
        , touchLeft = False
        , touchRight = False
        , keyWalkForward = False
        , keyWalkBack = False
        , touchWalk = False
        , gamepad = Gamepad.empty
        , combatTurnTarget = Nothing
    }


{-| Let go of the on-screen steering buttons. The HUD removes them when the
ship anchors, so their pointer-up never arrives: a held button would stay
down and turn the boat once the anchor is weighed. The keyboard keys are left
alone, since their key-up still comes.
-}
releaseSteerButtons : SailModel -> SailModel
releaseSteerButtons model =
    { model | touchLeft = False, touchRight = False }


silenceAudio : Cmd msg
silenceAudio =
    Ports.updateAudioState
        { active = False
        , windGain = 0
        , windHz = 0
        , washGain = 0
        , washHz = 0
        , hullGain = 0
        , toneHz = 0
        , toneGain = 0
        }


{-| Seconds the ROCKS warning stays up after the boat strikes an island.
-}
rockWarningSeconds : Float
rockWarningSeconds =
    1.5


{-| Rough-sea strain (see `Sails.Physics.roughSeaStrain`) above which the
POUNDING warning shows.
-}
poundingStrain : Float
poundingStrain =
    0.25


sfx : Sound -> Cmd msg
sfx sound =
    Ports.playSfx (Sound.encode sound)


mySlot : SailModel -> Int
mySlot model =
    model.multiplayer |> Maybe.map .mySlot |> Maybe.withDefault 1


{-| Set the current gamepad snapshot on a newly opened voyage so a button
already held from the shipyard is not treated as a fresh edge.
-}
setGamepad : Gamepad.State -> SailModel -> SailModel
setGamepad pad model =
    { model | gamepad = pad }


steerInput : SailModel -> Float
steerInput model =
    let
        touch =
            if model.touchRight && not model.touchLeft then
                1

            else if model.touchLeft && not model.touchRight then
                -1

            else
                0

        keys =
            if model.keyRight && not model.keyLeft then
                1

            else if model.keyLeft && not model.keyRight then
                -1

            else
                0

        padSteer =
            Gamepad.steer model.gamepad
    in
    if touch /= 0 then
        touch

    else if keys /= 0 then
        keys

    else if abs padSteer > 0.01 then
        padSteer

    else
        case model.combatTurnTarget of
            Just targetH ->
                let
                    rawErr =
                        targetH - model.state.heading

                    err =
                        rawErr - 360.0 * toFloat (floor ((rawErr + 180.0) / 360.0))
                in
                if abs err < 3.0 then
                    0

                else
                    clamp -1.0 1.0 (-err * 0.05)

            Nothing ->
                if model.tilt.enabled then
                    clamp -1 1 model.tiltSteer

                else
                    0


{-| What the cannons aim at: the pirate ships still afloat, the ghost ship
when it can be fought and the other players' ships. Never a crewmate's ship.
-}
aimPoints : SailModel -> List Vec3
aimPoints model =
    let
        pirates =
            afloatPirates model |> List.map (Tuple.second >> .position)

        remotes =
            remotePlayers model |> List.map .position

        ghost =
            if GhostShip.canTarget model.ghostShip then
                [ model.ghostShip.state.position ]

            else
                []
    in
    pirates ++ remotes ++ ghost


{-| What the cannons choose among (`Sails.Structures.cannonTargets`): the
foes of `aimPoints` while one is in range, else those and the other targets
in range: the peaceful ships afloat, the buildings and town piers still
standing and the harbours' piers.
-}
cannonTargets : SailModel -> List Vec3
cannonTargets model =
    Structures.cannonTargets model.state.position
        (aimPoints model)
        (List.map (Tuple.second >> .position) (trafficNow model)
            ++ Structures.pierAims Nothing (Harbours.intactFrom model.harbourDamage model.harbourFootprints)
            ++ List.map Structures.aimPoint (Structures.standing model.structures)
        )


{-| The pirates still afloat, with where they are now.
-}
afloatPirates : SailModel -> List ( Pirate, SailingState )
afloatPirates model =
    model.pirates
        |> List.filter (\p -> not (List.member p.id model.piratesSunk))
        |> List.map (\p -> ( p, onTheWaves model (Pirates.stateAt model.simTime p) ))


{-| The peaceful ships (`traffic`) still afloat, with where they are now.
-}
trafficNow : SailModel -> List ( Pirate, SailingState )
trafficNow model =
    model.traffic
        |> List.filter (\p -> not (List.member p.id model.trafficSunk))
        |> List.map (\p -> ( p, onTheWaves model (Pirates.stateAt model.simTime p) ))


{-| A pirate lifted onto the swell at its place.
-}
onTheWaves : SailModel -> SailingState -> SailingState
onTheWaves model ps =
    let
        r =
            Vec3.toRecord ps.position

        sea =
            (Weather.conditions model.course.wind model.weather).sea
    in
    { ps | position = vec3 r.x (Physics.seaElevation sea r.x r.z model.simTime) r.z }


remotePlayers : SailModel -> List Multiplayer.RemotePlayer
remotePlayers model =
    case model.multiplayer of
        Just r ->
            List.filter (\p -> p.slot /= r.mySlot) r.players

        Nothing ->
            []


horizontal : Vec3 -> Vec3 -> Float
horizontal a b =
    let
        pa =
            Vec3.toRecord a

        pb =
            Vec3.toRecord b
    in
    sqrt ((pa.x - pb.x) ^ 2 + (pa.z - pb.z) ^ 2)


update : SailMsg -> SailModel -> ( SailModel, Cmd SailMsg )
update msg model =
    if model.graphics.lost && pausedWhileLost msg then
        -- The voyage is paused while the WebGL context is lost (`Tick`
        -- does nothing): the player's inputs wait for it too.
        ( model, Cmd.none )

    else if isAshore model && blockedAshore msg then
        -- The crew is ashore: no one aboard to weigh anchor, fire the guns
        -- or set the sails.
        ( model, Cmd.none )

    else
        updateVoyage msg model


{-| Whether the land party is ashore.
-}
isAshore : SailModel -> Bool
isAshore model =
    case model.landParty of
        Ashore _ ->
            True

        Aboard ->
            False


{-| The inputs ignored while the land party is ashore: weighing anchor (the
ship stays at anchor until the party is back), the cannons and the sails.
-}
blockedAshore : SailMsg -> Bool
blockedAshore msg =
    case msg of
        DropAnchor ->
            True

        FireCannons ->
            True

        PointerFire _ ->
            True

        RaiseSail ->
            True

        LowerSail ->
            True

        _ ->
            False


{-| What this ship tells the room each frame (`GamePorts.sendMultiplayerTelemetry`):
where the ship is, its pitch, heading and heel, its speed and its share of
the course done.

It is always the ship, never the land party: the party is local only (see
the module docs), so while it is ashore the crew sees the ship at anchor.

-}
multiplayerTelemetry :
    SailingState
    -> CourseProgress
    ->
        { pos : List Float
        , rot : List Float
        , speed : Float
        , progress : Float
        , finished : Bool
        }
multiplayerTelemetry state progress =
    let
        p =
            Vec3.toRecord state.position
    in
    { pos = [ p.x, p.y, p.z ]
    , rot = [ state.pitch, state.heading, state.heel ]
    , speed = state.speed
    , progress = toFloat (List.length progress.harboursVisited)
    , finished = False
    }


{-| What `LandParty.canLand` needs to know of the voyage now: not wrecked,
the anchor, the boat and the island it would land on
(`LandParty.landingIsland`, the nearest that is not a skerry).
-}
landingFacts : SailModel -> LandParty.LandingFacts
landingFacts model =
    { racing = not (Hull.wrecked model.hull)
    , anchored = model.anchored
    , wrecked = Hull.wrecked model.hull
    , boat = model.state.position
    , island = LandParty.landingIsland model.course.islands model.state.position |> Maybe.map Tuple.second
    }


{-| Whether the land party, on board, may go ashore now (the HUD's "Land
party" button).
-}
partyCanLand : SailModel -> Bool
partyCanLand model =
    model.landParty == Aboard && LandParty.canLand (landingFacts model)


{-| The party stepping out on the island nearest the boat (its index in the
course's islands): at the ship's side (`LandParty.shoreEdge` nearest the
boat), facing inland, to walk up to its `LandParty.landingSite` while
`Landing` (`LandParty.landingPosition`).
-}
landOn : Int -> Sails.Types.Island -> Vec3 -> LandParty.Shore
landOn index isl boat =
    let
        site =
            LandParty.landingSite isl boat

        side =
            LandParty.shoreEdge isl boat

        -- The boat's heading convention: 0 along +X, 90 along -Z.
        inland =
            atan2 (Vec3.getZ site - isl.z) (isl.x - Vec3.getX site) * 180 / pi
    in
    { island = index
    , stage = Landing
    , position = side
    , heading = inland
    , speed = 0
    , landingSpot = site
    , sinceLanded = 0
    , landFrom = side
    , returnTo = side
    }


{-| The player's inputs that act on the voyage (steering, tilt, sail
setting, anchor, cannons, restart and the keys for them), ignored while the
WebGL context is lost so the paused voyage stays as it was. A tilt reading
still tracks the pitch; only the sail change it would make (`RaiseSail`,
`LowerSail`, back through `update`) is dropped, not queued. Tilt steering is
not paused: its sensor readings must keep flowing, or a steer held at full
lock would never be cleared after the restore. Help and mute keys, releasing
a key, leaving for the boats and the room's own news still go through.
-}
pausedWhileLost : SailMsg -> Bool
pausedWhileLost msg =
    case msg of
        Steer _ _ ->
            True

        TiltSteer _ ->
            False

        FireCannons ->
            True

        PointerFire _ ->
            True

        RaiseSail ->
            True

        LowerSail ->
            True

        DropAnchor ->
            True

        RestartCourse ->
            True

        LandParty ->
            True

        -- Calling the party back is always allowed, as leaving for the
        -- boats is: it only puts the crew back on board.
        ReturnToShip ->
            False

        -- As a steering button: held walking waits for the graphics (its
        -- release goes through `releaseControls` on the loss).
        Walk _ ->
            True

        KeyDown key ->
            not (List.member key [ "KeyH", "Slash", "KeyM", "Escape" ])

        Tick _ ->
            False

        KeyUp _ ->
            False

        TiltOrientation _ ->
            False

        GamepadInput _ _ ->
            False

        VisibilityChanged _ ->
            False

        WindowBlurred ->
            False

        ToggleMute ->
            False

        ToggleMusic ->
            False

        ToggleHelp ->
            False

        ToggleRoomQr ->
            False

        ReturnToShipyard ->
            False

        NewMap ->
            False

        CopyShareUrl ->
            False

        UpdateMultiplayerRoom _ ->
            False

        GraphicsLost ->
            False

        GraphicsRestored ->
            False

        FocusSettled ->
            False

        OpenTrade ->
            False

        CloseTrade ->
            False

        ConfirmDefaultTrade ->
            False

        BuyGood _ ->
            False

        SellGood _ ->
            False

        BuildPlot ->
            False

        OpenPlotBuilder _ ->
            False


{-| Populate lazy WebGL island shells (`bareShell`, `far`, and near `studs`)
before rendering in the browser. Headless tests that never render skip this
work.
-}
ensureRenderMeshes : SailModel -> SailModel
ensureRenderMeshes model =
    let
        eye =
            (CameraRig.followView model.follow).eye

        studRange =
            (Quality.settings model.quality).studRange
    in
    { model
        | islandMeshes =
            model.islandMeshes
                |> IslandMesh.ensureNearShells (World.islandPalette model.course.map) studRange eye
    }


updateVoyage : SailMsg -> SailModel -> ( SailModel, Cmd SailMsg )
updateVoyage msg model =
    case msg of
        Tick dtMs ->
            if model.graphics.lost then
                -- Nothing is drawn while the WebGL context is lost: the
                -- voyage waits for it to come back, and the wait is timed.
                ( { model | graphics = GraphicsLoss.tick dtMs model.graphics }, Cmd.none )

            else
                let
                    nextGuard =
                        FrameGuard.record dtMs model.frameGuard

                    renderScale =
                        toFloat (FrameGuard.scaled nextGuard 1000) / 1000

                    ( nextMonitor, shouldStepDown ) =
                        Quality.recordFrame dtMs renderScale model.frameMonitor

                    nextModel0 =
                        { model | frameGuard = nextGuard, frameMonitor = nextMonitor }

                    ( nextModel, qualityCmd ) =
                        if shouldStepDown then
                            stepDownQuality nextModel0

                        else
                            ( nextModel0, Cmd.none )

                    ( tickedModel, tickCmd ) =
                        tick (clamp 0.001 0.05 (dtMs / 1000)) nextModel
                in
                ( tickedModel, Cmd.batch [ qualityCmd, tickCmd ] )

        GraphicsLost ->
            let
                lostModel0 =
                    { model | graphics = GraphicsLoss.lost model.graphics }
                        |> releaseControls

                ( lostModel, qualityCmd ) =
                    if lostModel0.quality /= Low then
                        ( setQuality Low lostModel0, Ports.qualityTierChanged (Quality.toString Low) )

                    else
                        ( lostModel0, Cmd.none )
            in
            ( lostModel
            , Cmd.batch [ silenceAudio, qualityCmd ]
            )

        GraphicsRestored ->
            -- The old canvas's cached shaders and buffers died with its
            -- context: a new key makes Elm draw on a fresh canvas instead.
            ( { model | graphics = GraphicsLoss.restored model.graphics }, Cmd.none )

        Steer Left down ->
            ( { model | touchLeft = down }, Cmd.none )

        Steer Right down ->
            ( { model | touchRight = down }, Cmd.none )

        TiltSteer v ->
            ( { model | tiltSteer = clamp -1 1 v }, Cmd.none )

        TiltOrientation orientation ->
            if orientation.available then
                let
                    before =
                        model.tiltPitch

                    after =
                        TiltPitch.receive orientation.beta before

                    moved =
                        { model | tiltPitch = after }
                in
                if not model.tilt.enabled || after.zone == before.zone then
                    ( moved, Cmd.none )

                else
                    case after.zone of
                        TiltPitch.Forward ->
                            update RaiseSail moved

                        TiltPitch.Backward ->
                            update LowerSail moved

                        TiltPitch.Level ->
                            ( moved, Cmd.none )

            else
                ( model, Cmd.none )

        VisibilityChanged Browser.Events.Hidden ->
            -- A hidden tab gets no animation frames, so the last wind and
            -- wash sound would keep playing: silence it (the race is not
            -- paused; the next frame back in view sends the sound again).
            ( releaseControls model, silenceAudio )

        VisibilityChanged Browser.Events.Visible ->
            ( releaseControls model, Cmd.none )

        WindowBlurred ->
            -- The key-ups of keys held as the window loses focus go elsewhere.
            ( releaseControls model, Cmd.none )

        GamepadInput padState edges ->
            handleGamepadInput padState edges model

        FireCannons ->
            -- A ship with built cannons fires one of them, chosen and
            -- ranged exactly as a tap does (`fireChosenCannon`). Only a
            -- ship with none fires the old hull broadside.
            if List.isEmpty model.cannons then
                let
                    aimTarget =
                        case Physics.findBroadsideTarget model.state (cannonTargets model) of
                            Just ( _, aim, _ ) ->
                                let
                                    p =
                                        Vec3.toRecord aim

                                    s =
                                        Vec3.toRecord model.state.position
                                in
                                vec3 (p.x - s.x) 0 (p.z - s.z)

                            Nothing ->
                                let
                                    rad =
                                        degrees model.state.heading
                                in
                                vec3 (cos rad) 0 (0 - sin rad)
                in
                fireInAimDirection aimTarget model

            else
                fireChosenCannon (CannonPick.allCannons model.cannons) model

        PointerFire tap ->
            let
                tapped =
                    { model | touchShoot = tap.pointerType == "touch" }
            in
            -- Only a tap on one of the drawn cannons fires, from that
            -- cannon (ahead, astern or out to its side). A tap near several
            -- fires the one nearest the foe. Taps anywhere else do nothing.
            case CannonPick.tapCandidates (CameraRig.followView model.follow) model.viewportWidth model.viewportHeight model.state model.cannons { x = tap.x, y = tap.y } of
                [] ->
                    ( model, Cmd.none )

                candidates ->
                    fireChosenCannon candidates tapped

        RaiseSail ->
            ( { model | sailLevel = stepSailLevel 1 model.sailLevel }, Cmd.none )

        LowerSail ->
            ( { model | sailLevel = stepSailLevel -1 model.sailLevel }, Cmd.none )

        DropAnchor ->
            if model.anchored then
                ( { model
                    | anchored = False
                    , sailLevel = Physics.defaultSailLevel
                    , tradeOpen = False
                    , toast = Just ( T.anchorWeighedToast model.language, 1.5 )
                  }
                , sfx Sound.AnchorWeigh
                )

            else if Physics.canDropAnchor (intactWaypoints model) model.progress model.state then
                let
                    ( newProgress, passed ) =
                        Physics.dropAnchorProgress (intactWaypoints model) model.state model.progress

                    state =
                        model.state

                    stoppedState =
                        { state | speed = 0 }

                    passedToast =
                        case passed of
                            Just _ ->
                                Just ( T.harbourToast model.language (List.length newProgress.harboursVisited) (List.length model.course.waypoints) ++ " · " ++ T.coinsGained model.language Coins.harbourDocked, 2.0 )

                            Nothing ->
                                Nothing
                in
                ( { model
                    | progress = newProgress
                    , state = stoppedState
                    , sailLevel = 0
                    , toast = passedToast
                    , anchored = True
                  }
                    |> releaseSteerButtons
                , Cmd.batch
                    (sfx Sound.AnchorDrop
                        :: (case passed of
                                Just _ ->
                                    [ sfx (Sound.Coins Coins.harbourDocked)
                                    , sfx Sound.Bell
                                    ]

                                Nothing ->
                                    []
                           )
                    )
                )

            else
                let
                    state =
                        model.state
                in
                ( { model
                    | anchored = True
                    , sailLevel = 0
                    , state = { state | speed = 0 }
                    , toast = Just ( T.anchorDroppedToast model.language, 1.5 )
                  }
                    |> releaseSteerButtons
                , sfx Sound.AnchorDrop
                )

        LandParty ->
            case ( model.landParty, LandParty.landingIsland model.course.islands model.state.position ) of
                ( Aboard, Just ( index, isl ) ) ->
                    if LandParty.canLand (landingFacts model) then
                        let
                            shore =
                                landOn index isl model.state.position
                        in
                        ( { model | landParty = Ashore shore, band = Just LandParty.newBand, tradeOpen = False }
                        , if model.multiplayer == Nothing then
                            Cmd.none

                          else
                            GamePorts.sendMultiplayerEvents [ Crew.landedEvent model.crewClock index shore.landingSpot shore.heading ]
                        )

                    else
                        ( model, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        ReturnToShip ->
            case model.landParty of
                Ashore shore ->
                    case ( shore.stage, List.head (List.drop shore.island model.course.islands) ) of
                        ( OnFoot, Just isl ) ->
                            -- Heading back (`Returning`): the party walks to
                            -- the ship's side (`walkParty`) and then boards
                            -- (`reboard`). It walks on its own: let go of the
                            -- walk keys and the steering and Walk buttons.
                            ( { model
                                | landParty = Ashore (LandParty.startReturn isl model.state.position shore)
                                , keyWalkForward = False
                                , keyWalkBack = False
                                , touchWalk = False
                              }
                                |> releaseSteerButtons
                            , Cmd.none
                            )

                        _ ->
                            -- Still walking up from the boat (`Landing`) or
                            -- already on the way back: nothing to do.
                            ( model, Cmd.none )

                Aboard ->
                    ( model, Cmd.none )

        Walk down ->
            -- The HUD's Walk button, held: only ashore (letting go always).
            ( { model | touchWalk = down && isAshore model }, Cmd.none )

        ToggleMute ->
            ( { model | audioMuted = not model.audioMuted }, GamePorts.setAudioMuted (not model.audioMuted) )

        ToggleMusic ->
            ( { model | musicMuted = not model.musicMuted }, Ports.setMusicMuted (not model.musicMuted) )

        ToggleHelp ->
            ( { model | showHelp = not model.showHelp, showRoomQr = False }
            , if model.showHelp then
                Cmd.none

              else
                -- Opening: keyboard and screen-reader focus moves into the dialog.
                focusById HUD.helpDialogId
            )

        ToggleRoomQr ->
            let
                opening =
                    model.multiplayer /= Nothing && not model.showRoomQr
            in
            ( { model | showRoomQr = opening, showHelp = False }
            , if opening then
                focusById HUD.roomQrDialogId

              else if model.showRoomQr then
                -- Closing: focus goes back to the button that opened it.
                focusById HUD.roomQrButtonId

              else
                Cmd.none
            )

        FocusSettled ->
            ( model, Cmd.none )

        KeyDown key ->
            case key of
                "ArrowLeft" ->
                    ( { model | keyLeft = True }, Cmd.none )

                "KeyA" ->
                    ( { model | keyLeft = True }, Cmd.none )

                "ArrowRight" ->
                    ( { model | keyRight = True }, Cmd.none )

                "KeyD" ->
                    ( { model | keyRight = True }, Cmd.none )

                "KeyQ" ->
                    update LowerSail model

                "KeyE" ->
                    update RaiseSail model

                "KeyH" ->
                    update ToggleHelp model

                -- Escape closes an open dialog (help, room QR, or harbour trade).
                "Escape" ->
                    if model.showHelp then
                        update ToggleHelp model

                    else if model.showRoomQr then
                        update ToggleRoomQr model

                    else if model.tradeOpen then
                        update CloseTrade model

                    else
                        ( model, Cmd.none )

                "Slash" ->
                    update ToggleHelp model

                "Space" ->
                    update DropAnchor model

                "KeyB" ->
                    update DropAnchor model

                "KeyF" ->
                    update FireCannons model

                "ArrowUp" ->
                    if isAshore model then
                        ( { model | keyWalkForward = True }, Cmd.none )

                    else
                        update RaiseSail model

                "ArrowDown" ->
                    if isAshore model then
                        ( { model | keyWalkBack = True }, Cmd.none )

                    else
                        update LowerSail model

                "KeyW" ->
                    if isAshore model then
                        ( { model | keyWalkForward = True }, Cmd.none )

                    else
                        update RaiseSail model

                "KeyS" ->
                    if isAshore model then
                        ( { model | keyWalkBack = True }, Cmd.none )

                    else
                        update LowerSail model

                "PageUp" ->
                    update RaiseSail model

                "PageDown" ->
                    update LowerSail model

                "KeyM" ->
                    update ToggleMute model

                "KeyN" ->
                    update ToggleMusic model

                "KeyL" ->
                    update LandParty model

                "KeyT" ->
                    if model.tradeOpen then
                        update CloseTrade model

                    else
                        update OpenTrade model

                "KeyP" ->
                    openNearbyPlotBuilder model

                "KeyR" ->
                    update RestartCourse model

                "Enter" ->
                    if Hull.wrecked model.hull then
                        update RestartCourse model

                    else if Physics.canDropAnchor (intactWaypoints model) model.progress model.state then
                        update DropAnchor model

                    else
                        ( model, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        KeyUp key ->
            case key of
                "ArrowLeft" ->
                    ( { model | keyLeft = False }, Cmd.none )

                "KeyA" ->
                    ( { model | keyLeft = False }, Cmd.none )

                "ArrowRight" ->
                    ( { model | keyRight = False }, Cmd.none )

                "KeyD" ->
                    ( { model | keyRight = False }, Cmd.none )

                "ArrowUp" ->
                    ( { model | keyWalkForward = False }, Cmd.none )

                "KeyW" ->
                    ( { model | keyWalkForward = False }, Cmd.none )

                "ArrowDown" ->
                    ( { model | keyWalkBack = False }, Cmd.none )

                "KeyS" ->
                    ( { model | keyWalkBack = False }, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        RestartCourse ->
            let
                cachedMeshes =
                    if Dict.isEmpty model.builtPlots && List.isEmpty model.structures.fallen then
                        Just model.islandMeshes

                    else
                        Nothing

                fresh =
                    initSailWith cachedMeshes model.language model.boat model.course model.audioMuted model.multiplayer model.tilt model.viewportWidth model.viewportHeight
                        |> setMusicMuted model.musicMuted
            in
            ( withSea (model.run + 1)
                { fresh
                    | multiplayer = model.multiplayer
                    , run = model.run + 1
                    , frameGuard = model.frameGuard
                    , graphics = model.graphics
                    , weather = Weather.init (World.weatherProfile model.course.map) (weatherSeed model.course model.multiplayer (model.run + 1))
                    , difficulty = model.difficulty
                    , sailLevel = model.sailLevel
                    , tiltPitch = TiltPitch.calibrate model.tiltPitch
                    , shareBase = model.shareBase

                    -- Back to the start line alone: the crew's voyage goes on.
                    , crewClock = model.crewClock
                }
            , Cmd.batch
                [ GamePorts.calibrateTilt ()
                , if isAshore model && model.multiplayer /= Nothing then
                    GamePorts.sendMultiplayerEvents [ Crew.boardedEvent model.crewClock model.state.position ]

                  else
                    Cmd.none
                ]
            )

        CopyShareUrl ->
            ( model
            , GamePorts.copyShareUrl
                (model.multiplayer |> Maybe.map (\r -> roomHash r.roomId) |> Maybe.withDefault "")
            )

        UpdateMultiplayerRoom room ->
            let
                -- Crewmates' ships wrecked: they break up into their own
                -- bricks here too.
                crewWrecks =
                    Crew.heardWrecks room
                        |> List.concatMap
                            (\w ->
                                case List.filter (\p -> p.slot == w.slot) room.players of
                                    player :: _ ->
                                        Wreck.burst (Wreck.RemoteShip player.vehicleId) w.position w.heading 0

                                    [] ->
                                        []
                            )

                -- The crewmates' cannon shots fly on here, and their land
                -- parties stand on their islands (or are gone).
                numberedShots =
                    List.indexedMap (\i b -> { b | id = model.nextCannonId + i }) (Crew.heardShots model.crewClock room)
            in
            ( { model
                | debris = model.debris ++ crewWrecks
                , cannonballs = model.cannonballs ++ numberedShots
                , nextCannonId = model.nextCannonId + List.length numberedShots
                , remoteCrews = Crew.heardCrews room model.remoteCrews
                , multiplayer = Just room
              }
            , Cmd.none
            )

        ReturnToShipyard ->
            ( model, Cmd.none )

        NewMap ->
            ( model, Cmd.none )

        OpenTrade ->
            if intactHarbourAt model /= Nothing then
                ( { model | tradeOpen = True }, Cmd.none )

            else
                ( model, Cmd.none )

        CloseTrade ->
            ( { model | tradeOpen = False }, Cmd.none )

        ConfirmDefaultTrade ->
            case intactHarbourAt model of
                Just wp ->
                    let
                        mapSeed =
                            model.course.map.seed

                        offer =
                            Trading.defaultOffer mapSeed wp.index model.trading model.progress.coins

                        applyResult res =
                            case res of
                                Just ( nextTrading, nextCoins ) ->
                                    let
                                        progress =
                                            model.progress
                                    in
                                    ( { model
                                        | trading = nextTrading
                                        , progress = { progress | coins = nextCoins }
                                        , tradeOpen = False
                                      }
                                    , Cmd.none
                                    )

                                Nothing ->
                                    ( { model | tradeOpen = False }, Cmd.none )
                    in
                    case offer of
                        Trading.Buy good _ ->
                            applyResult (Trading.buy mapSeed wp.index good model.trading model.progress.coins)

                        Trading.Sell good _ ->
                            applyResult (Trading.sell mapSeed wp.index good model.trading model.progress.coins)

                        Trading.Close ->
                            ( { model | tradeOpen = False }, Cmd.none )

                Nothing ->
                    ( { model | tradeOpen = False }, Cmd.none )

        BuyGood good ->
            case intactHarbourAt model of
                Just wp ->
                    case Trading.buy model.course.map.seed wp.index good model.trading model.progress.coins of
                        Just ( nextTrading, nextCoins ) ->
                            let
                                progress =
                                    model.progress
                            in
                            ( { model | trading = nextTrading, progress = { progress | coins = nextCoins } }, Cmd.none )

                        Nothing ->
                            ( model, Cmd.none )

                Nothing ->
                    ( { model | tradeOpen = False }, Cmd.none )

        SellGood good ->
            case intactHarbourAt model of
                Just wp ->
                    case Trading.sell model.course.map.seed wp.index good model.trading model.progress.coins of
                        Just ( nextTrading, nextCoins ) ->
                            let
                                progress =
                                    model.progress
                            in
                            ( { model | trading = nextTrading, progress = { progress | coins = nextCoins } }, Cmd.none )

                        Nothing ->
                            ( model, Cmd.none )

                Nothing ->
                    ( { model | tradeOpen = False }, Cmd.none )

        BuildPlot ->
            ( model, Cmd.none )

        OpenPlotBuilder _ ->
            ( model, Cmd.none )


openNearbyPlotBuilder : SailModel -> ( SailModel, Cmd SailMsg )
openNearbyPlotBuilder model =
    case model.landParty of
        Ashore shore ->
            case LandParty.nearbyPlot (List.concatMap .plots model.islandMeshes) shore of
                Just plot ->
                    let
                        existing =
                            Dict.get plot.id model.builtPlots
                    in
                    ( model
                    , Task.perform OpenPlotBuilder
                        (Task.succeed
                            { plot = plot
                            , existingDoc = Maybe.map .doc existing
                            , existingBricks = Maybe.map .brickCount existing |> Maybe.withDefault 0
                            }
                        )
                    )

                Nothing ->
                    ( model, Cmd.none )

        Aboard ->
            ( model, Cmd.none )


applySailMsgs : List SailMsg -> SailModel -> ( SailModel, Cmd SailMsg )
applySailMsgs msgs model =
    List.foldl
        (\m ( accModel, accCmd ) ->
            let
                ( nextModel, nextCmd ) =
                    update m accModel
            in
            ( nextModel, Cmd.batch [ accCmd, nextCmd ] )
        )
        ( model, Cmd.none )
        msgs


handleGamepadInput : Gamepad.State -> Gamepad.Edges -> SailModel -> ( SailModel, Cmd SailMsg )
handleGamepadInput padState edges model =
    let
        m0 =
            { model | gamepad = padState }
    in
    if m0.graphics.lost then
        if edges.back || (m0.showHelp && edges.b) then
            update ToggleHelp m0

        else
            ( m0, Cmd.none )

    else if m0.showHelp then
        if edges.b || edges.back || edges.start then
            update ToggleHelp m0

        else
            ( m0, Cmd.none )

    else if m0.showRoomQr then
        if edges.b || edges.back then
            update ToggleRoomQr m0

        else
            ( m0, Cmd.none )

    else if m0.tradeOpen then
        if edges.a then
            update ConfirmDefaultTrade m0

        else if edges.b then
            update CloseTrade m0

        else
            ( m0, Cmd.none )

    else if Hull.wrecked m0.hull then
        if edges.a || edges.start then
            update RestartCourse m0

        else if edges.back then
            update ToggleHelp m0

        else
            ( m0, Cmd.none )

    else if isAshore m0 then
        if edges.y || edges.b then
            update ReturnToShip m0

        else if edges.a then
            openNearbyPlotBuilder m0

        else if edges.back || edges.start then
            update ToggleHelp m0

        else
            ( m0, Cmd.none )

    else
        let
            sailMsgs =
                if edges.rb || edges.dpadUp then
                    [ RaiseSail ]

                else if edges.lb || edges.dpadDown then
                    [ LowerSail ]

                else
                    []

            fireMsgs =
                if edges.rt || edges.x then
                    [ FireCannons ]

                else
                    []

            primaryMsgs =
                if edges.b then
                    [ DropAnchor ]

                else if edges.y then
                    [ LandParty ]

                else if edges.a then
                    if intactHarbourAt m0 /= Nothing then
                        [ OpenTrade ]

                    else if m0.anchored && LandParty.canLand (landingFacts m0) then
                        [ LandParty ]

                    else
                        [ DropAnchor ]

                else if edges.back || edges.start then
                    [ ToggleHelp ]

                else
                    []
        in
        applySailMsgs (sailMsgs ++ fireMsgs ++ primaryMsgs) m0


intactHarbourAt : SailModel -> Maybe Waypoint
intactHarbourAt model =
    if model.anchored then
        Physics.harbourAt model.course model.state
            |> Maybe.andThen
                (\wp ->
                    if Harbours.isWrecked model.harbourDamage wp.index then
                        Nothing

                    else
                        Just wp
                )

    else
        Nothing


{-| Apply a compiled player-built plot prop onto `islandMeshes`, `structures`,
and `builtPlots`.
-}
applyBuiltPlot : IslandDressing.PlotPlan -> BuiltPlot -> BrickProps.PropModel -> SailModel -> SailModel
applyBuiltPlot plot built propModel model =
    let
        nextIslandMeshes =
            List.indexedMap
                (\i entry ->
                    if i == plot.island then
                        IslandMesh.applyBuiltPlot plot.id propModel entry

                    else
                        entry
                )
                model.islandMeshes
    in
    { model
        | islandMeshes = nextIslandMeshes
        , structures = Structures.registerBuiltPlot plot.island plot propModel model.structures
        , builtPlots = Dict.insert plot.id built model.builtPlots
    }


fireInAimDirection : Vec3 -> SailModel -> ( SailModel, Cmd SailMsg )
fireInAimDirection aimDir =
    fireShot (\m -> Physics.fireTowardsFrom m.cannons (mySlot m) m.state aimDir (cannonTargets m) m.nextCannonId) aimDir


{-| Fire one of the `candidates` (from a tap, `CannonPick.tapCandidates`,
or the F key, `CannonPick.allCannons`): the one nearest the foe
(`CannonPick.selectCannon` with `CannonPick.nearestFoe`), from its own
muzzle, with the power that fits the foe's distance when the foe is in that
cannon's arc (`Physics.fireCannonAt`). The tap and the F key share this one
path.
-}
fireChosenCannon : List ( Muzzle, Float ) -> SailModel -> ( SailModel, Cmd SailMsg )
fireChosenCannon candidates m =
    let
        foe =
            CannonPick.nearestFoe m.state (cannonTargets m)
    in
    case CannonPick.selectCannon m.state foe candidates of
        Just muzzle ->
            fireCannonShot muzzle foe m

        Nothing ->
            ( m, Cmd.none )


{-| Fire one built cannon at `foe` (see `Physics.fireCannonAt`): along its
own barrel, or at the foe when it is in the cannon's arc. Unlike a broadside
it sets no turn target, so a bow or stern chaser never swings the ship
sideways, and the camera looks along the shot (`CameraRig.setCannonShotFocus`)
while the ball flies, then swings back to the heading.
-}
fireCannonShot : Muzzle -> Maybe Vec3 -> SailModel -> ( SailModel, Cmd SailMsg )
fireCannonShot muzzle foe m =
    fireShotWith True
        (\s -> Physics.fireCannonAt muzzle foe (mySlot s) s.state s.nextCannonId)
        (Vec3.sub (Physics.cannonShotVelocity m.state muzzle foe) (Physics.shipVelocity m.state))
        m


{-| Fire the balls `shoot` makes (see `Physics.fireTowardsFrom`) when the
guns are loaded and the race is on; `aimDir` is the camera's shot bearing
when nothing is fired.
-}
fireShot : (SailModel -> ( List Cannonball, Float, Float )) -> Vec3 -> SailModel -> ( SailModel, Cmd SailMsg )
fireShot =
    fireShotWith False


{-| `fireShot`; with `cannon` True (a single built cannon) the ship is not
turned and the camera follows the shot along its bearing.
-}
fireShotWith : Bool -> (SailModel -> ( List Cannonball, Float, Float )) -> Vec3 -> SailModel -> ( SailModel, Cmd SailMsg )
fireShotWith cannon shoot aimDir m =
    if m.cannonCooldown <= 0 && not (Hull.wrecked m.hull) then
        let
            ( balls, _, targetHeading ) =
                shoot m

            -- World bearing of the shot, in the same convention as heading:
            -- the way the ball actually flies (its horizontal velocity),
            -- falling back to the aim direction if nothing was fired.
            -- The camera rides with the ship, so this is the ball's
            -- velocity relative to the ship (the ship's own velocity,
            -- which an untargeted ball carries, taken off).
            aimRec =
                Vec3.toRecord aimDir

            shotBearing =
                balls
                    |> List.head
                    |> Maybe.map (Physics.shotBearing m.state)
                    |> Maybe.withDefault (atan2 aimRec.x aimRec.z * 180.0 / pi)

            -- In a room the crew's games fly these balls too, from here.
            shotsCmd =
                if m.multiplayer == Nothing then
                    Cmd.none

                else
                    GamePorts.sendMultiplayerEvents (List.map (Crew.cannonShotEvent m.crewClock) balls)

            -- A single cannon's shot may go ahead or astern: the camera
            -- turns to look along it, and the ship is not turned.
            newFollow =
                if cannon then
                    CameraRig.setCannonShotFocus shotBearing 1.8 m.follow

                else
                    CameraRig.setShootFocus shotBearing 1.8 m.follow
        in
        ( { m
            | cannonballs = m.cannonballs ++ balls
            , cannonCooldown = cannonReload
            , nextCannonId = m.nextCannonId + List.length balls
            , follow = newFollow
            , combatTurnTarget =
                if cannon then
                    Nothing

                else
                    Just targetHeading
          }
        , Cmd.batch [ sfx Sound.CannonFire, shotsCmd ]
        )

    else
        ( m, Cmd.none )


{-| The party ashore, on board once it has walked back to the ship's side
(`LandParty.returned`).
-}
reboard : LandParty.Shore -> Party
reboard shore =
    if LandParty.returned shore then
        Aboard

    else
        Ashore shore


{-| The land party after `dt` seconds (`LandParty.step`): ashore it walks
with the held walk keys or Walk button and turns with the steering
(`steerInput`: keys, steering buttons or tilt) on its island's ground,
walks up from the boat while landing and back to it while returning, and
boards once back (`reboard`). Aboard, nothing changes.
-}
walkParty : Float -> SailModel -> Party
walkParty dt model =
    case model.landParty of
        Ashore shore ->
            let
                ground =
                    case List.head (List.drop shore.island model.islandMeshes) of
                        Just meshes ->
                            Just (LandParty.groundOf meshes)

                        Nothing ->
                            List.head (List.drop shore.island model.course.islands)
                                |> Maybe.map (\isl -> { island = isl, obstacles = [] })
            in
            case ground of
                Just g ->
                    reboard
                        (LandParty.step dt
                            { forward = model.keyWalkForward || model.touchWalk || Gamepad.walkForward model.gamepad
                            , back = model.keyWalkBack || Gamepad.walkBackward model.gamepad
                            , turn = steerInput model
                            }
                            g
                            shore
                        )

                Nothing ->
                    model.landParty

        Aboard ->
            Aboard


stepSailLevel : Int -> Int -> Int
stepSailLevel delta level =
    clamp 0 (List.length Physics.sailLevels - 1) (level + delta)


tick : Float -> SailModel -> ( SailModel, Cmd SailMsg )
tick dt model =
    let
        ( nextTiltPitch, tiltRepeat ) =
            if model.tilt.enabled then
                TiltPitch.tick dt model.tiltPitch

            else
                ( model.tiltPitch, Nothing )

        nextSailLevel =
            case tiltRepeat of
                Just TiltPitch.Forward ->
                    stepSailLevel 1 model.sailLevel

                Just TiltPitch.Backward ->
                    stepSailLevel -1 model.sailLevel

                _ ->
                    model.sailLevel

        time =
            model.simTime + dt

        wreckedBefore =
            Hull.wrecked model.hull

        racing =
            not wreckedBefore

        ( weather, boltStruck ) =
            Weather.step dt model.weather

        conditions =
            Weather.conditions model.course.wind weather

        sailed =
            if model.anchored then
                let
                    s =
                        model.state

                    pos =
                        Vec3.toRecord s.position
                in
                { s
                    | speed = 0
                    , position = vec3 pos.x (Physics.seaElevation conditions.sea pos.x pos.z time) pos.z
                    , sail = Tuple.second (Physics.sailLevel nextSailLevel)
                }

            else
                Physics.stepBoat
                    { dt = dt
                    , time = time
                    , steer = steerInput model
                    , throttle =
                        if racing then
                            if model.anchored then
                                0

                            else
                                1

                        else
                            0
                    , sea = conditions.sea
                    , sail = Tuple.second (Physics.sailLevel nextSailLevel)
                    }
                    conditions.wind
                    model.boat
                    model.course.islands
                    model.state

        -- Far off the course a current carries the boat back towards it, and
        -- a pirate ship in its way bumps it off (`Physics.bumpShips`).
        drifted =
            if racing && not model.anchored then
                Physics.driftWith dt (Physics.courseCurrent (Physics.courseRoute model.course) sailed.position) sailed

            else
                sailed

        otherShips =
            List.map (\( p, ps ) -> { position = ps.position, radius = Pirates.collisionRadius p.kind }) (piratesNow ++ trafficNow { model | simTime = time })
                ++ (remotePlayers model |> List.map (\rp -> { position = rp.position, radius = shipBumpRadius }))
                ++ (if GhostShip.canTarget model.ghostShip then
                        [ { position = model.ghostShip.state.position, radius = shipBumpRadius } ]

                    else
                        []
                   )

        bumpedShips =
            Physics.bumpShips otherShips drifted
                |> Physics.keepInArena dt (Physics.sailingArena model.course.arena model.course.islands)

        -- The harbours' and towns' piers are solid (`Sails.Harbours`): slow, the boat
        -- stops against one; at ramming speed it smashes it.
        standingPiers =
            Harbours.intactFrom model.harbourDamage model.harbourFootprints

        standingTownPiers =
            Structures.standingTownPiers model.structures

        ( afterHarbourPiers, rammedHarbours ) =
            if model.anchored then
                ( bumpedShips, [] )

            else
                Harbours.collide standingPiers bumpedShips

        ( afterTownPiers, rammedTownPiers ) =
            if model.anchored then
                ( afterHarbourPiers, [] )

            else
                Harbours.collide standingTownPiers afterHarbourPiers

        solidDecor =
            Physics.solidDecorOf model.course

        bumpedDrifted =
            if model.anchored then
                afterTownPiers

            else
                Physics.collideDecor solidDecor afterTownPiers

        reefImpact =
            Physics.checkReefGrounding (Physics.reefsOf model.course) model.boat model.state bumpedDrifted

        decorHit =
            Physics.decorImpact solidDecor model.state bumpedDrifted

        state =
            case reefImpact of
                Just _ ->
                    { bumpedDrifted | bumped = True, speed = bumpedDrifted.speed * 0.6 }

                Nothing ->
                    bumpedDrifted

        rock =
            case Physics.rockImpact model.course.islands model.state state of
                Just s ->
                    Just s

                Nothing ->
                    case decorHit of
                        Just s ->
                            Just s

                        Nothing ->
                            reefImpact

        roughSea =
            Physics.roughSeaStrain conditions.sea time model.boat state

        hull =
            Hull.step dt
                racing
                { rock = rock
                , cannonHits =
                    (if boarding then
                        1

                     else
                        0
                    )
                        + boatHitCount
                , roughSea = roughSea
                }
                model.hull

        justWrecked =
            Hull.wrecked hull && not wreckedBefore

        knocked =
            hull.health < model.hull.health - 3

        steppedDebris =
            if justWrecked then
                Wreck.breakUp (Wreck.Ship { name = model.boat.name, scale = 1 }) state

            else
                Wreck.step dt conditions.sea time model.debris

        -- Floating debris the boat sails through is fished out and patches
        -- the hull (`Sails.Wreck.salvage`), only while racing, as damage
        -- counts only while racing, and only while the hull is hurt and
        -- afloat (otherwise the pieces float on until they expire).
        ( debrisCollected, repairedHull, debris ) =
            if racing then
                Wreck.salvage state.position hull steppedDebris

            else
                ( 0, hull, steppedDebris )

        ( progressAfterHarbours, passed ) =
            if racing then
                let
                    openHarbours =
                        intactWaypoints model

                    ( p, passedWp ) =
                        Physics.stepProgress dt state openHarbours model.progress
                in
                if Physics.canDropAnchor openHarbours model.progress state then
                    -- In interactive sailing, docking requires the anchor icon to drop anchor.
                    -- Time in berth accumulates for the mooring indicator, but the harbour does not mark visited until anchor is dropped:
                    -- Nor does it earn the harbour's coins before then.
                    ( { p
                        | harboursVisited = model.progress.harboursVisited
                        , coins = model.progress.coins
                        , berthSeconds = min (Physics.dockSeconds - 0.05) p.berthSeconds
                      }
                    , Nothing
                    )

                else
                    ( p, passedWp )

            else
                ( model.progress, Nothing )

        ( flying, splashes ) =
            Physics.stepProjectiles conditions.sea dt time model.cannonballs

        -- The boat's own balls go for pirates, ghost ship and other players;
        -- balls from others (pirates or other players) can hit this boat.
        ( ownFlying, othersFlying ) =
            List.partition (\b -> b.sourceSlot == mySlot model) flying

        ( afterBoatHits, boatFlashes, boatHitCount ) =
            Physics.checkBoatHits state.position othersFlying

        ( pirateShots, nextShotId, pirateGuns ) =
            if racing then
                pirateVolleys dt state model.structures model.nextCannonId piratesNow model.pirateGuns

            else
                ( [], model.nextCannonId, model.pirateGuns )

        -- Pirates where they are this frame (`Sails.Pirates`). Cannonballs
        -- can hit them, the ghost ship, or other player ships.
        piratesNow =
            afloatPirates { model | simTime = time }

        ghostTargets =
            if GhostShip.canTarget model.ghostShip then
                [ { slot = GhostShip.ghostShipSlot, position = model.ghostShip.state.position, radius = shipHitRadius } ]

            else
                []

        remoteTargets =
            remotePlayers model
                |> List.map (\rp -> { slot = rp.slot, position = rp.position, radius = shipHitRadius })

        -- The peaceful ships afloat this frame: the boat's balls hit and
        -- sink them as they do the pirates.
        trafficAfloat =
            trafficNow { model | simTime = time }

        shipsToCheck =
            List.map (\( p, ps ) -> { slot = Pirates.shipSlot p.id, position = ps.position, radius = Pirates.hitRadius p.kind }) (piratesNow ++ trafficAfloat)
                ++ ghostTargets
                ++ remoteTargets

        ( afterShipHits, pirateFlashes, pirateSlotsHit ) =
            Physics.checkShipHits ownFlying shipsToCheck

        -- The boat's own balls hit the piers still standing, too: after
        -- `Harbours.hitsToDestroy` hits a pier is smashed.
        ( afterPirates, harbourFlashes, harbourHits ) =
            Harbours.checkHits (List.filter (\( i, _ ) -> not (List.member i rammedHarbours)) standingPiers) afterShipHits

        ( harbourDamage, shotDownHarbours ) =
            Harbours.recordHits harbourHits (List.foldl Harbours.wreck model.harbourDamage rammedHarbours)

        pierDebris =
            List.concatMap
                (\( i, fp ) ->
                    if List.member i rammedHarbours then
                        Harbours.ram fp bumpedShips.heading bumpedShips.speed

                    else if List.member i shotDownHarbours then
                        Harbours.smash fp 0 0

                    else
                        []
                )
                standingPiers

        smashedHarbours =
            rammedHarbours ++ shotDownHarbours

        -- Balls hitting the buildings and town piers still standing
        -- (`Sails.Structures`): the boat's own balls hit both, the patrol
        -- ships' balls only buildings. At its durability one falls.
        standingStructures =
            Structures.standing model.structures
                |> List.filter (\s -> not (List.member s.id rammedTownPiers))

        ( afterStructures, structureFlashes, ownStructureHits ) =
            Structures.checkHits standingStructures afterPirates

        ( othersAfterStructures, otherStructureFlashes, otherStructureHits ) =
            Structures.checkHits (List.filter (.kind >> Structures.isBuilding) standingStructures) afterBoatHits

        rammedTownPierHits =
            List.concatMap (List.repeat (Structures.durability Structures.TownPier)) rammedTownPiers

        ( structures, fallen ) =
            Structures.recordHits (World.islandPalette model.course.map) model.islandMeshes (rammedTownPierHits ++ ownStructureHits ++ otherStructureHits) model.structures

        townPierDebris =
            fallen.structures
                |> List.filter (\s -> s.kind == Structures.TownPier)
                |> List.concatMap (\s -> Wreck.burst Wreck.HarbourPier (vec3 s.x 0 s.z) 0 0)

        -- A bar over each structure or ship hit shows the hits it has left.
        damageMarks =
            List.foldl
                (\( i, fp ) pool ->
                    if List.member i harbourHits then
                        DamageMarks.hit ("harbour:" ++ String.fromInt i) (vec3 fp.x 4.2 fp.z) (Harbours.hitsLeft harbourDamage i) Harbours.hitsToDestroy pool

                    else
                        pool
                )
                (DamageMarks.step dt model.damageMarks)
                standingPiers
                |> (\pool ->
                        List.foldl
                            (\s acc ->
                                if List.member s.id (ownStructureHits ++ otherStructureHits) then
                                    DamageMarks.hit ("structure:" ++ String.fromInt s.id) (Structures.topPoint s) (Structures.hitsLeft structures s) (Structures.durability s.kind) acc

                                else
                                    acc
                            )
                            pool
                            standingStructures
                   )
                |> shipDamageMarks
                    { pirates = piratesNow ++ trafficAfloat
                    , pirateHits = pirateHitsNow
                    , ghost = model.ghostShip
                    , remotes = remotePlayers model
                    , slotsHit = pirateSlotsHit
                    , ownSlot = mySlot model
                    , ownPosition = state.position
                    , ownHit = boatHitCount > 0
                    , ownHull = repairedHull
                    }

        -- Each cannon hit adds to a pirate ship's count; it sinks when the
        -- count reaches `Pirates.hitsToSink`.
        pirateHitsNow =
            List.foldl
                (\slot acc -> Dict.update slot (\m -> Just (Maybe.withDefault 0 m + 1)) acc)
                model.pirateHits
                pirateSlotsHit

        -- The ships (pirates or peaceful ones) whose count reached
        -- `Pirates.hitsToSink` this frame.
        sunkAmong ships =
            List.filter
                (\( p, _ ) ->
                    let
                        slot =
                            Pirates.shipSlot p.id
                    in
                    List.member slot pirateSlotsHit
                        && (Dict.get slot pirateHitsNow |> Maybe.withDefault 0)
                        >= Pirates.hitsToSink
                )
                ships

        sunkNow =
            sunkAmong piratesNow

        -- Peaceful ships sunk this frame: they cost coins (`Coins.peacefulSunk`),
        -- are not counted as ships sunk, and never carry a standard.
        trafficSunkNow =
            sunkAmong trafficAfloat

        scheduleRespawn sunk schedule =
            List.foldl
                (\( p, _ ) acc -> Dict.insert p.id (time + Pirates.respawnSeconds) acc)
                schedule
                sunk

        respawnScheduled =
            scheduleRespawn sunkNow model.pirateRespawnAt

        trafficRespawnScheduled =
            scheduleRespawn trafficSunkNow model.trafficRespawnAt

        -- The sunk ships whose time is up, once the boat is 50 m off.
        respawnedFrom schedule ships =
            ships
                |> List.filterMap
                    (\p ->
                        case Dict.get p.id schedule of
                            Just readyAt ->
                                if time >= readyAt then
                                    let
                                        piratePos =
                                            (Pirates.stateAt time p).position

                                        dx =
                                            Vec3.getX piratePos - Vec3.getX state.position

                                        dz =
                                            Vec3.getZ piratePos - Vec3.getZ state.position
                                    in
                                    if dx * dx + dz * dz >= 50.0 * 50.0 then
                                        Just p.id

                                    else
                                        Nothing

                                else
                                    Nothing

                            Nothing ->
                                Nothing
                    )

        respawnedIds =
            respawnedFrom respawnScheduled model.pirates

        trafficRespawnedIds =
            respawnedFrom trafficRespawnScheduled model.traffic

        piratesSunkAfter =
            (model.piratesSunk ++ List.map (Tuple.first >> .id) sunkNow)
                |> List.filter (\id -> not (List.member id respawnedIds))

        pirateRespawnAtAfter =
            List.foldl Dict.remove respawnScheduled respawnedIds

        trafficSunkAfter =
            (model.trafficSunk ++ List.map (Tuple.first >> .id) trafficSunkNow)
                |> List.filter (\id -> not (List.member id trafficRespawnedIds))

        trafficRespawnAtAfter =
            List.foldl Dict.remove trafficRespawnScheduled trafficRespawnedIds

        pirateHitsAfter =
            List.foldl (\id acc -> Dict.remove (Pirates.shipSlot id) acc) pirateHitsNow (respawnedIds ++ trafficRespawnedIds)

        ( updatedGhostShip, ghostAppeared, ghostBanished ) =
            GhostShip.step time model.weather pirateSlotsHit model.ghostShip

        agedStandards =
            Physics.stepStandards dt model.standards

        droppedOnWreckStandards =
            if justWrecked then
                case model.state.carriedStandard of
                    Just f ->
                        List.map
                            (\s ->
                                if s == CarriedBy (mySlot model) f then
                                    AtSea f model.state.position 0.0

                                else
                                    s
                            )
                            agedStandards

                    Nothing ->
                        agedStandards

            else
                agedStandards

        droppedPirateStandards =
            List.foldl
                (\( p, ps ) stds ->
                    let
                        slot =
                            Pirates.shipSlot p.id
                    in
                    List.map
                        (\s ->
                            case s of
                                CarriedBy sSlot f ->
                                    if sSlot == slot then
                                        AtSea f ps.position 0.0

                                    else
                                        s

                                _ ->
                                    s
                        )
                        stds
                )
                droppedOnWreckStandards
                sunkNow

        regalia =
            if justWrecked then
                { standards = droppedPirateStandards
                , carriedStandard = Nothing
                , toast = Maybe.map (\f -> ( T.standardDroppedToast f model.language, 1.8 )) model.state.carriedStandard
                , repatriated = False
                }

            else if racing then
                case model.state.carriedStandard of
                    Nothing ->
                        let
                            recoverableAtSea =
                                droppedPirateStandards
                                    |> List.filter (Physics.canRecoverStandardAtSea state.position)
                                    |> List.head
                        in
                        case recoverableAtSea of
                            Just (AtSea f _ _) ->
                                let
                                    slot =
                                        mySlot model

                                    updatedStandards =
                                        List.map
                                            (\s ->
                                                case s of
                                                    AtSea sf _ _ ->
                                                        if sf == f then
                                                            CarriedBy slot f

                                                        else
                                                            s

                                                    _ ->
                                                        s
                                            )
                                            droppedPirateStandards
                                in
                                { standards = updatedStandards
                                , carriedStandard = Just f
                                , toast = Just ( T.standardSeizedToast f model.language, 2.0 )
                                , repatriated = False
                                }

                            _ ->
                                let
                                    enemyFactions =
                                        [ Pirates, BlueCoats, RedCoats ]
                                            |> List.filter (\f -> f /= model.playerFaction)

                                    seizableFaction =
                                        enemyFactions
                                            |> List.filter
                                                (\f ->
                                                    List.any (Physics.canSeizeStandard state.position state.speed model.course f) droppedPirateStandards
                                                )
                                            |> List.head
                                in
                                case seizableFaction of
                                    Just enemyFaction ->
                                        let
                                            slot =
                                                mySlot model

                                            updatedStandards =
                                                List.map
                                                    (\s ->
                                                        if s == AtCitadel enemyFaction then
                                                            CarriedBy slot enemyFaction

                                                        else
                                                            s
                                                    )
                                                    droppedPirateStandards
                                        in
                                        { standards = updatedStandards
                                        , carriedStandard = Just enemyFaction
                                        , toast = Just ( T.standardSeizedToast enemyFaction model.language, 2.0 )
                                        , repatriated = False
                                        }

                                    Nothing ->
                                        { standards = droppedPirateStandards
                                        , carriedStandard = Nothing
                                        , toast = Nothing
                                        , repatriated = False
                                        }

                    Just carriedEnemy ->
                        if Physics.canRepatriateStandard state.position state.speed model.course model.playerFaction (Just carriedEnemy) then
                            let
                                slot =
                                    mySlot model

                                updatedStandards =
                                    List.map
                                        (\s ->
                                            if s == CarriedBy slot carriedEnemy then
                                                AtCitadel carriedEnemy

                                            else
                                                s
                                        )
                                        droppedPirateStandards
                            in
                            { standards = updatedStandards
                            , carriedStandard = Nothing
                            , toast = Just ( T.standardRepatriatedToast carriedEnemy model.language, 2.5 )
                            , repatriated = True
                            }

                        else
                            { standards = droppedPirateStandards
                            , carriedStandard = Just carriedEnemy
                            , toast = Nothing
                            , repatriated = False
                            }

            else
                { standards = droppedPirateStandards
                , carriedStandard = model.state.carriedStandard
                , toast = Nothing
                , repatriated = False
                }

        finalState =
            { state | carriedStandard = regalia.carriedStandard }

        boardingPirate =
            if racing && model.pirateCooldown <= 0 then
                piratesNow
                    |> List.filter (\( p, ps ) -> horizontal state.position ps.position <= Pirates.boardingRange p.kind)
                    |> List.map Tuple.first
                    |> List.head

            else
                Nothing

        boarding =
            boardingPirate /= Nothing

        countedHits =
            List.length sunkNow

        treasure =
            if racing then
                Physics.reachedTreasure state model.course.treasures progressAfterHarbours.treasureFound

            else
                []

        -- The coins of this frame (`Sails.Coins`); the harbour's coins
        -- are already in `progressAfterHarbours`.
        sunkCoins =
            Coins.pirateSunk * List.length sunkNow

        boardingCoins =
            if boarding then
                Coins.pirateBoarded

            else
                0

        treasureCoins =
            Coins.treasureChest * List.length treasure

        peacefulCost =
            Coins.peacefulSunk * List.length trafficSunkNow

        seaScored =
            { progressAfterHarbours
                | shipsSunk = progressAfterHarbours.shipsSunk + countedHits
                , treasureFound = progressAfterHarbours.treasureFound ++ List.map .id treasure
                , coins = max 0 (progressAfterHarbours.coins + sunkCoins + boardingCoins + treasureCoins - peacefulCost)
            }

        -- The land party on foot digs up an X it walks onto: the party's
        -- position counts, never the boat's (`LandParty.collectLandTreasure`).
        ( landScored, landDug ) =
            if racing then
                LandParty.collectLandTreasure walked model.landTreasures seaScored

            else
                ( seaScored, [] )

        -- Caught by the pirate band: they take `Coins.pirateBoarded` of
        -- the coins, never below 0; treasure already dug up stays.
        progress =
            if caught then
                { landScored | coins = max 0 (landScored.coins - Coins.pirateBoarded) }

            else
                landScored

        caughtCoins =
            landScored.coins - progress.coins

        landCoins =
            Coins.treasureChest * List.length landDug

        -- Coins flying: a burst out of each ship sunk, a pop over the boat
        -- for a boarding fought off or a chest taken aboard.
        coinSeed =
            round (time * 60)

        newCoins =
            (if sunkCoins > 0 then
                List.concatMap (\( p, ps ) -> Coins.burst (coinSeed + p.id) ps.position) sunkNow

             else
                []
            )
                ++ (if boardingCoins + treasureCoins > 0 then
                        Coins.pop coinSeed (Physics.shipVelocity state) state.position

                    else
                        []
                   )
                ++ List.concatMap (\t -> Coins.pop (coinSeed + t.id) (vec3 0 0 0) t.position) landDug

        treasureToast =
            if List.isEmpty treasure && List.isEmpty landDug then
                Nothing

            else
                Just ( T.treasureToast model.language (treasureCoins + landCoins), 1.6 )

        passToast =
            case passed of
                Just _ ->
                    Just ( T.harbourToast model.language (List.length progress.harboursVisited) (List.length model.course.waypoints) ++ " · " ++ T.coinsGained model.language Coins.harbourDocked, 1.0 )

                Nothing ->
                    Nothing

        harbourToast =
            if not (List.isEmpty smashedHarbours) then
                Just ( T.harbourSmashedToast model.language, 1.8 )

            else
                case List.reverse harbourHits of
                    i :: _ ->
                        Just ( T.harbourHitToast model.language (Harbours.hitsLeft harbourDamage i), 1.2 )

                    [] ->
                        Nothing

        hitToast =
            if countedHits > 0 then
                Just ( T.hitToast model.language, 1.0 )

            else
                Nothing

        hullToast =
            if justWrecked then
                Just ( T.shipwrecked model.language, 2.0 )

            else
                case boardingPirate of
                    Just pirate ->
                        Just ( T.factionBoardingToast pirate.faction model.language ++ " " ++ T.coinsGained model.language boardingCoins, 1.4 )

                    Nothing ->
                        case ( sunkNow, trafficSunkNow ) of
                            ( ( sunkPirate, _ ) :: _, _ ) ->
                                Just ( T.factionSunkToast sunkPirate.faction model.language ++ " " ++ T.coinsGained model.language sunkCoins, 1.4 )

                            ( [], _ :: _ ) ->
                                Just ( T.peacefulSunkToast model.language Coins.peacefulSunk, 1.6 )

                            ( [], [] ) ->
                                if knocked then
                                    Just ( T.hullDamagedToast model.language (Hull.percent repairedHull), 1.2 )

                                else
                                    Nothing

        reefToast =
            case reefImpact of
                Just _ ->
                    Just ( T.reefScrapeToast model.language, 1.8 )

                Nothing ->
                    Nothing

        ghostToast =
            if ghostBanished then
                Just ( T.ghostShipBanishedToast model.language, 2.5 )

            else if ghostAppeared then
                Just ( T.ghostShipAppearedToast model.language, 2.0 )

            else
                Nothing

        -- The pirate band coming ashore, by the faction of its ship, and
        -- the party caught.
        bandToast =
            case bandLanding of
                Just l ->
                    Just ( T.bandLandedToast l.faction model.language, 2.2 )

                Nothing ->
                    if caught then
                        Just ( T.partyCaughtToast model.language caughtCoins, 2.2 )

                    else
                        Nothing

        toast =
            case List.filterMap identity [ bandToast, ghostToast, reefToast, regalia.toast, hullToast, passToast, harbourToast, treasureToast, hitToast ] of
                t :: _ ->
                    Just t

                [] ->
                    model.toast
                        |> Maybe.andThen
                            (\( s, left ) ->
                                if left - dt > 0 then
                                    Just ( s, left - dt )

                                else
                                    Nothing
                            )

        -- Battle sounds from others' balls carry only `combatHearingRange`.
        nearBoat =
            withinEarshot state.position

        ownBallIds =
            model.cannonballs
                |> List.filter (\b -> b.sourceSlot == mySlot model)
                |> List.map .id

        heardSplash splash =
            List.member splash.id ownBallIds || nearBoat splash.position

        heardFall s =
            List.member s.id ownStructureHits || nearBoat (vec3 s.x 0 s.z)

        sfxCmds =
            [ case passed of
                Just _ ->
                    sfx Sound.Bell

                Nothing ->
                    Cmd.none

            -- What the boat's balls struck this frame, plus what others'
            -- balls struck within earshot (`combatHearingRange`): the
            -- biggest event speaks (a ship sunk over a pier smashed over a
            -- mere hit), and a splash only when nothing was hit.
            , if not (List.isEmpty sunkNow && List.isEmpty trafficSunkNow) then
                sfx Sound.ShipSunk

              else if not (List.isEmpty smashedHarbours) || List.any heardFall fallen.structures then
                sfx Sound.Collapse

              else if not (List.isEmpty pirateFlashes) then
                sfx Sound.HitShip

              else if not (List.isEmpty harbourFlashes) then
                sfx Sound.HitDock

              else if not (List.isEmpty structureFlashes) || List.any (.position >> nearBoat) otherStructureFlashes then
                sfx Sound.HitBuilding

              else if List.any heardSplash splashes then
                sfx (Sound.Splash 0.5)

              else
                Cmd.none

            -- A pirate volley is heard only within earshot of the boat.
            , if List.any (.position >> nearBoat) pirateShots then
                sfx Sound.EnemyCannon

              else
                Cmd.none
            , if sunkCoins + boardingCoins + treasureCoins + landCoins > 0 then
                sfx (Sound.Coins (sunkCoins + boardingCoins + treasureCoins + landCoins))

              else
                Cmd.none
            , if boltStruck && not model.audioMuted then
                sfx Sound.Thunder

              else
                Cmd.none
            , if state.bumped && not model.state.bumped then
                sfx Sound.Bump

              else
                Cmd.none
            , if justWrecked then
                sfx Sound.Shipwrecked

              else if knocked then
                sfx (Sound.HullHit (clamp 0.4 1 ((model.hull.health - hull.health) / 20)))

              else
                Cmd.none
            , if regalia.repatriated then
                sfx Sound.Finish

              else
                Cmd.none
            , if ghostBanished then
                sfx Sound.GhostBanish

              else if ghostAppeared then
                sfx Sound.GhostAppear

              else
                Cmd.none
            , if debrisCollected > 0 then
                sfx Sound.DebrisCollected

              else
                Cmd.none
            ]

        aspect =
            toFloat (max 1 model.viewportWidth) / toFloat (max 1 model.viewportHeight)

        -- A hard knock on rock jolts the camera by how hard it was; the
        -- boat breaking up jolts it fully. Nudges do not.
        shake =
            (if racing then
                Maybe.withDefault 0 (Maybe.map CameraRig.knockShake rock)

             else
                0
            )
                + (if justWrecked then
                    1

                   else if not (List.isEmpty rammedHarbours) then
                    0.6

                   else
                    0
                  )

        -- The land party ashore after this frame's walk (`walkParty`);
        -- back on board at once when the ship is wrecked (also mid-way
        -- through the walk there or back).
        walked =
            if Hull.wrecked hull then
                Aboard

            else
                walkParty dt model

        -- The pirate band (`LandParty.Band`) after this frame, while the
        -- race is on: its clock runs while the party is on foot; when due
        -- (`LandParty.bandDue`) the nearest hostile ship afloat lands it
        -- (`bandLanding`, none once every hostile ship is sunk; a sea
        -- without hostile ships, `Sails.Difficulty` NoNpcs, never lands
        -- the band, so nothing comes from the island); landed, it
        -- walks at the party, and catches it (`caught`) from the next frame.
        ( steppedBand, bandLanding, caught ) =
            case ( walked, model.band ) of
                ( Ashore shore, Just b ) ->
                    case ( racing, List.head (List.drop shore.island model.course.islands) ) of
                        ( True, Just isl ) ->
                            let
                                stepped =
                                    LandParty.pirateStep dt isl shore b

                                landing =
                                    if not (LandParty.bandDue shore stepped) then
                                        Nothing

                                    else if List.isEmpty model.pirates then
                                        Nothing

                                    else
                                        LandParty.pirateLanding model.playerFaction
                                            isl
                                            shore.position
                                            (List.map (\( p, ps ) -> ( p.faction, ps.position )) piratesNow)
                            in
                            case landing of
                                Just l ->
                                    ( Just (LandParty.landBand isl shore.position l stepped), landing, False )

                                Nothing ->
                                    ( Just stepped, Nothing, LandParty.captured shore stepped )

                        _ ->
                            ( Just b, Nothing, False )

                _ ->
                    ( model.band, Nothing, False )

        -- Caught, the party is taken back to the ship at once.
        landParty =
            if caught then
                Aboard

            else
                walked

        -- No band while the party is aboard: the next landing starts afresh.
        band =
            if landParty == Aboard then
                Nothing

            else
                steppedBand

        -- Back on board this frame: the HUD hides the steering and Walk
        -- buttons at anchor, so their pointer-up never comes.
        boarded =
            isAshore model && landParty == Aboard

        -- Ashore, the camera follows the party instead of the ship.
        follow =
            (case landParty of
                Ashore shore ->
                    CameraRig.stepFollow dt aspect shore.position shore.heading shore.speed Nothing model.follow

                Aboard ->
                    CameraRig.stepFollow dt aspect state.position state.heading state.speed Nothing model.follow
            )
                |> CameraRig.jolt shake

        audioCmd =
            if model.audioMuted then
                Cmd.none

            else
                Ports.updateAudioState
                    { active = not (Hull.wrecked hull)
                    , windGain = clamp 0 0.9 ((0.15 + 0.35 * state.sailPower) * (0.6 + 0.4 * conditions.wind.speed / model.course.wind.speed) + 0.2 * conditions.rain)
                    , windHz = 300 + 200 * state.sailPower + 120 * conditions.gloom
                    , washGain = clamp 0 0.6 (state.speed / 14)
                    , washHz = 140 + state.speed * 20
                    , hullGain = clamp 0 0.2 (abs state.heel / 40)
                    , toneHz = 0
                    , toneGain = 0
                    }

        telemetryCmd =
            case model.multiplayer of
                Just _ ->
                    GamePorts.sendMultiplayerTelemetry (multiplayerTelemetry state progress)

                Nothing ->
                    Cmd.none

        celebration =
            if regalia.repatriated then
                Wreck.burst Wreck.GhostShip state.position state.heading 0
                    |> Wreck.unsalvageable

            else
                []

        crewClock =
            if model.multiplayer /= Nothing then
                model.crewClock + dt

            else
                model.crewClock

        -- This ship was just wrecked in a room: the crew sees it break up.
        -- The party ashore is sent about twice a second as it walks, so the
        -- crewmates see it move.
        crewAtCmd =
            case ( landParty, model.multiplayer ) of
                ( Ashore shore, Just _ ) ->
                    if floor (crewClock * 2) /= floor ((crewClock - dt) * 2) then
                        GamePorts.sendMultiplayerEvents [ Crew.crewAtEvent crewClock shore.island shore.position shore.heading ]

                    else
                        Cmd.none

                _ ->
                    Cmd.none

        boardedCmd =
            if boarded && model.multiplayer /= Nothing then
                GamePorts.sendMultiplayerEvents [ Crew.boardedEvent crewClock state.position ]

            else
                Cmd.none

        wreckedCmd =
            if justWrecked then
                Cmd.batch
                    [ focusById HUD.wreckedSailAgainId
                    , if model.multiplayer /= Nothing then
                        GamePorts.sendMultiplayerEvents [ Crew.wreckedEvent crewClock state.position state.heading ]

                      else
                        Cmd.none
                    ]

            else
                Cmd.none

        ghostDebris =
            if ghostBanished then
                Wreck.breakUp Wreck.GhostShip updatedGhostShip.state

            else
                []

        newCooldown =
            max 0 (model.cannonCooldown - dt)
    in
    ( { model
        | state = state
        , progress = progress
        , follow = follow
        , simTime = time
        , tiltPitch = nextTiltPitch
        , sailLevel = nextSailLevel
        , weather = weather
        , cannonballs = afterStructures ++ othersAfterStructures ++ pirateShots
        , impacts = Physics.stepImpacts dt (model.impacts ++ splashes ++ pirateFlashes ++ harbourFlashes ++ boatFlashes ++ structureFlashes ++ otherStructureFlashes ++ fallen.flashes)
        , piratesSunk = piratesSunkAfter
        , pirateHits = pirateHitsAfter
        , pirateRespawnAt = pirateRespawnAtAfter
        , trafficSunk = trafficSunkAfter
        , trafficRespawnAt = trafficRespawnAtAfter
        , standards = regalia.standards
        , pirateCooldown =
            if boarding then
                Pirates.boardingCooldown

            else
                max 0 (model.pirateCooldown - dt)
        , cannonCooldown = newCooldown
        , nextCannonId = nextShotId
        , pirateGuns = pirateGuns
        , toast = toast
        , hull = repairedHull
        , rockTimer =
            if racing && rock /= Nothing then
                rockWarningSeconds

            else
                max 0 (model.rockTimer - dt)
        , seaStrain =
            if racing then
                roughSea

            else
                0
        , debris =
            debris
                ++ List.concatMap (\( p, ps ) -> Wreck.breakUp (pirateWreck p) ps) (sunkNow ++ trafficSunkNow)
                ++ pierDebris
                ++ townPierDebris
                ++ ghostDebris
                ++ celebration
        , flyingCoins = Coins.step dt model.flyingCoins ++ newCoins
        , crewClock = crewClock
        , ghostShip = updatedGhostShip
        , harbourDamage = harbourDamage
        , structures = structures
        , islandMeshes =
            if List.isEmpty fallen.structures then
                model.islandMeshes

            else
                Structures.islandsFor structures model.islandMeshes

        -- A player's building shot down leaves its plot empty
        -- (`Structures.builtPlotId`): it is no longer built, so it can be
        -- built on afresh (at the full brick price) and is not saved.
        , builtPlots =
            List.foldl Dict.remove model.builtPlots (List.filterMap Structures.builtPlotId fallen.structures)
        , damageMarks = damageMarks
        , landParty = landParty
        , band = band
        , keyWalkForward = model.keyWalkForward && not boarded
        , keyWalkBack = model.keyWalkBack && not boarded
        , touchLeft = model.touchLeft && not boarded
        , touchRight = model.touchRight && not boarded
        , touchWalk = model.touchWalk && not boarded
        , combatTurnTarget =
            case model.combatTurnTarget of
                Just targetH ->
                    let
                        rawErr =
                            targetH - state.heading

                        err =
                            rawErr - 360.0 * toFloat (floor ((rawErr + 180.0) / 360.0))
                    in
                    if abs err < 3.0 || model.touchLeft || model.touchRight || model.keyLeft || model.keyRight || abs (Gamepad.steer model.gamepad) > 0.01 || model.anchored || (model.tilt.enabled && model.tiltSteer /= 0) then
                        Nothing

                    else
                        Just targetH

                Nothing ->
                    Nothing
      }
    , Cmd.batch (audioCmd :: telemetryCmd :: wreckedCmd :: boardedCmd :: crewAtCmd :: sfxCmds)
    )


{-| The harbours whose piers are still intact and can be docked at.
-}
intactWaypoints : SailModel -> List Waypoint
intactWaypoints model =
    List.filter (\wp -> not (Harbours.isWrecked model.harbourDamage wp.index)) model.course.waypoints


{-| What a sunk patrol ship breaks up into: the parts of its own kind's
model (`Pirates.shipNameFor`), at its kind's size (`Pirates.shipScale`).
-}
pirateWreck : Pirate -> Wreck.Source
pirateWreck pirate =
    Wreck.Ship { name = Pirates.shipNameFor pirate, scale = Pirates.shipScale pirate.kind }


{-| The pirates in reach of the boat fire at it when their guns are ready
(`Pirates.reach`, `Pirates.reloadSeconds`): one lobbed ball each, from the
pirate's own gun slot. With the boat out of reach a pirate fires at the
nearest building in reach on a rival faction's island instead
(`Structures.npcTarget`). Returns the new balls, the next ball id and how
long each pirate's gun has left to reload.
-}
pirateVolleys : Float -> SailingState -> Structures.State -> Int -> List ( Pirate, SailingState ) -> Dict Int Float -> ( List Cannonball, Int, Dict Int Float )
pirateVolleys dt boat structures nextId pirates guns =
    List.foldl
        (\( pirate, ps ) ( balls, id, reload ) ->
            let
                left =
                    (Dict.get pirate.id reload |> Maybe.withDefault 0) - dt

                target =
                    if left <= 0 then
                        Structures.npcTarget Pirates.reach
                            ps.position
                            boat.position
                            (List.map Structures.aimPoint (Structures.rivalBuildings pirate.faction structures))

                    else
                        Nothing
            in
            case target of
                Just aim ->
                    let
                        shot =
                            Physics.fireCannons (Pirates.shipSlot pirate.id) ps [ aim ] id
                    in
                    ( balls ++ shot, id + List.length shot, Dict.insert pirate.id (Pirates.reloadSeconds pirate) reload )

                Nothing ->
                    ( balls, id, Dict.insert pirate.id (max 0 left) reload )
        )
        ( [], nextId, guns )
        pirates


{-| Move focus to the element with this id (a dialog as it opens, its
button as it closes); nothing if it is not on the page.
-}
focusById : String -> Cmd SailMsg
focusById id =
    Task.attempt (\_ -> FocusSettled) (Dom.focus id)


{-| Decode global keydowns, ignoring Enter and Space when focus sits on an
interactive HTML control so native button/link activation does not double-fire
with global shortcuts.
-}
keyDownDecoder : Decode.Decoder SailMsg
keyDownDecoder =
    Decode.map2 Tuple.pair
        (Decode.field "code" Decode.string)
        (Decode.oneOf [ Decode.at [ "target", "tagName" ] Decode.string, Decode.succeed "" ])
        |> Decode.andThen
            (\( code, tagName ) ->
                let
                    interactive =
                        List.member (String.toUpper tagName) [ "BUTTON", "A", "INPUT", "TEXTAREA", "SELECT" ]
                in
                if interactive && (code == "Enter" || code == "Space") then
                    Decode.fail "interactive target"

                else
                    Decode.succeed (KeyDown code)
            )


subscriptions : SailModel -> Sub SailMsg
subscriptions _ =
    Sub.batch
        [ Browser.Events.onAnimationFrameDelta Tick
        , Browser.Events.onKeyDown keyDownDecoder
        , Browser.Events.onKeyUp (Decode.map KeyUp (Decode.field "code" Decode.string))
        , Browser.Events.onVisibilityChange VisibilityChanged
        , Ports.windowBlurred (\() -> WindowBlurred)
        , GamePorts.tiltSteer TiltSteer
        , GamePorts.tiltOrientationReceived TiltOrientation
        ]



-- VIEW


{-| The sail tint of the player's own boat: in a room its seat's colour, so
the sails read the same to its player as to the crewmates; alone, the sails
keep their own white.
-}
ownSailTint : SailModel -> Maybe Vec3
ownSailTint model =
    model.multiplayer |> Maybe.map (\r -> slotTint r.mySlot)


slotTint : Int -> Vec3
slotTint slot =
    case slot of
        1 ->
            vec3 0.2 0.45 0.95

        2 ->
            vec3 0.92 0.2 0.18

        3 ->
            vec3 0.98 0.82 0.15

        _ ->
            vec3 0.2 0.75 0.3


{-| Geometry of another player's ship by vehicle id (see `Main`), and whether
it is still on its way.
-}
type alias RemoteShipLookup =
    String -> { mesh : Maybe ShipMesh, loading : Bool }


{-| Another player's boat, in their player colour: the ship they shared (a
built-in boat or their own build), or the default boat until it arrives.
-}
remoteBoat : List StandardState -> RemoteShipLookup -> Multiplayer.RemotePlayer -> RenderBoat
remoteBoat standards remoteShip p =
    let
        rot =
            Vec3.toRecord p.rotation
    in
    { mesh = (remoteShip p.vehicleId).mesh
    , state =
        { position = p.position
        , heading = rot.y
        , speed = p.speed
        , steer = 0
        , sailPower = 1
        , sailAngle = 30
        , heel = rot.z
        , pitch = rot.x
        , bumped = False
        , sail = 1
        , carriedStandard = standardForCarrier p.slot standards
        }
    , sailTint = Just (slotTint p.slot)
    , isGhost = False
    , anchored = False
    , scale = 1
    }


{-| A pirate ship as drawn: its kind's model (`Pirates.shipNameFor`) at its
kind's size (`Pirates.shipScale`), with its faction's sails.
-}
pirateBoat : List StandardState -> (String -> Maybe ShipMesh) -> ( Pirate, SailingState ) -> RenderBoat
pirateBoat standards meshFor ( pirate, state ) =
    { mesh = meshFor (Pirates.shipNameFor pirate)
    , state =
        case standardForCarrier (Pirates.shipSlot pirate.id) standards of
            Just f ->
                { state | carriedStandard = Just f }

            Nothing ->
                state
    , sailTint = Just (Pirates.sailTint pirate)
    , isGhost = False
    , anchored = False
    , scale = Pirates.shipScale pirate.kind
    }


{-| A peaceful ship as drawn (`traffic`): its kind's model at its kind's
size, under plain canvas sails (`Pirates.peacefulTint`), never with a
standard aboard.
-}
peacefulBoat : (String -> Maybe ShipMesh) -> ( Pirate, SailingState ) -> RenderBoat
peacefulBoat meshFor ( pirate, state ) =
    { mesh = meshFor (Pirates.shipNameFor pirate)
    , state = state
    , sailTint = Just Pirates.peacefulTint
    , isGhost = False
    , anchored = False
    , scale = Pirates.shipScale pirate.kind
    }


{-| Draw the race. `meshFor` looks up a boat's brick geometry by boat name
(see `Main`); the player's own boat is looked up as `model.boat.name`.
-}
viewSail :
    SailModel
    ->
        { onReturnToShipyard : SailMsg
        , onRestartCourse : SailMsg
        , onNewMap : SailMsg
        , meshFor : String -> Maybe ShipMesh
        , remoteShip : RemoteShipLookup
        , props : Render.Props
        }
    -> Html SailMsg
viewSail model callbacks =
    viewRace model callbacks model.multiplayer


viewRace :
    SailModel
    -> { onReturnToShipyard : SailMsg, onRestartCourse : SailMsg, onNewMap : SailMsg, meshFor : String -> Maybe ShipMesh, remoteShip : RemoteShipLookup, props : Render.Props }
    -> Maybe RoomState
    -> Html SailMsg
viewRace model callbacks maybeRoom =
    let
        wrecked =
            Hull.wrecked model.hull

        -- A wrecked boat is drawn as its loose bricks (`debris`) instead.
        ownBoat =
            if wrecked then
                []

            else
                [ { mesh = callbacks.meshFor model.boat.name, state = model.state, sailTint = ownSailTint model, isGhost = False, anchored = model.anchored, scale = 1 } ]

        ghostBoat =
            if model.ghostShip.active then
                [ Render.ghostBoat (callbacks.meshFor NpcShips.frigateName) model.ghostShip.state ]

            else
                []

        -- The boats of the scene by slot, for the ships' durability bars
        -- to follow (`shipMarksFollow`).
        slottedBoats =
            List.map (\b -> ( mySlot model, b )) ownBoat
                ++ List.map (\rp -> ( rp.slot, remoteBoat model.standards callbacks.remoteShip rp )) (remotePlayers model)
                ++ List.map (\( p, ps ) -> ( Pirates.shipSlot p.id, pirateBoat model.standards callbacks.meshFor ( p, ps ) )) (afloatPirates model)
                ++ List.map (\( p, ps ) -> ( Pirates.shipSlot p.id, peacefulBoat callbacks.meshFor ( p, ps ) )) (trafficNow model)
                ++ List.map (\b -> ( GhostShip.ghostShipSlot, b )) ghostBoat

        boats =
            List.map Tuple.second slottedBoats

        -- The weather of this frame, worked out once for the scene and the HUD.
        conditions =
            Weather.conditions model.course.wind model.weather

        shipMeshOf source =
            case source of
                Wreck.Ship ship ->
                    callbacks.meshFor ship.name

                Wreck.RemoteShip vehicleId ->
                    (callbacks.remoteShip vehicleId).mesh

                Wreck.GhostShip ->
                    callbacks.meshFor NpcShips.frigateName

                Wreck.HarbourPier ->
                    callbacks.meshFor (Scenery.key Scenery.pier)

        worldArgs =
            { course = model.course
            , harboursVisited = model.progress.harboursVisited
            , boats = boats
            , balls = model.cannonballs
            , impacts = model.impacts
            , time = model.simTime
            , weather = conditions
            , scenery = callbacks.meshFor
            , treasureFound = model.progress.treasureFound
            , landTreasures = List.filter (\t -> not (List.member t.id model.progress.landFound)) model.landTreasures
            , props = callbacks.props
            , islandMeshes = model.islandMeshes
            , debris = model.debris
            , coins = model.flyingCoins
            , shipMeshOf = shipMeshOf
            , standards = model.standards
            , harbourDamage = model.harbourDamage
            , structures = model.structures
            , damageMarks = shipMarksFollow (CameraRig.followView model.follow) slottedBoats model.damageMarks
            , landParty = model.landParty
            , remoteCrews =
                if model.multiplayer == Nothing then
                    []

                else
                    Dict.values model.remoteCrews
            , band = model.band
            , quality = model.quality
            , renderScale = toFloat (FrameGuard.scaled model.frameGuard 1000) / 1000
            }
    in
    div
        [ Attr.class "is-racing fixed inset-0 overflow-hidden bg-brand select-none font-sans"

        -- A tap anywhere in the race starts tilt steering where the phone
        -- still has to ask for the sensor (iOS), see tilt-steer.js.
        , Attr.attribute "data-tilt-start" ""
        ]
        [ -- Alone or in an online room, the player's own follow view fills
          -- the screen; the other players' boats sail in it. Keyed by the
          -- graphics generation, see `GraphicsRestored`.
          Keyed.node "div"
            [ Attr.class "absolute inset-0 z-0"
            , on "pointerdown"
                (Decode.map3 (\x y pt -> PointerFire { x = x, y = y, pointerType = pt })
                    (Decode.field "clientX" Decode.float)
                    (Decode.field "clientY" Decode.float)
                    (Decode.at [ "pointerType" ] Decode.string)
                )
            ]
            [ ( GraphicsLoss.canvasKey "world" model.graphics
              , Render.renderWorld
                    (GraphicsLoss.canvasEvents { onLost = GraphicsLost, onRestored = GraphicsRestored })
                    (CameraRig.followView model.follow)
                    worldArgs
                    (FrameGuard.scaled model.frameGuard model.viewportWidth)
                    (FrameGuard.scaled model.frameGuard model.viewportHeight)
              )
            ]
        , if wrecked then
            HUD.viewWrecked model.language { onRestart = callbacks.onRestartCourse, onExit = callbacks.onReturnToShipyard }

          else
            let
                harbourAtBoat =
                    intactHarbourAt model

                tradeModal =
                    if model.tradeOpen then
                        harbourAtBoat
                            |> Maybe.map
                                (\wp ->
                                    let
                                        mapSeed =
                                            model.course.map.seed
                                    in
                                    { market = Trading.harbourMarketFor mapSeed wp.index model.trading
                                    , trading = model.trading
                                    , coins = model.progress.coins
                                    , defaultOffer = Trading.defaultOffer mapSeed wp.index model.trading model.progress.coins
                                    }
                                )

                    else
                        Nothing

                nearbyPlot =
                    case model.landParty of
                        Ashore shore ->
                            LandParty.nearbyPlot (List.concatMap .plots model.islandMeshes) shore

                        Aboard ->
                            Nothing

                canBuildPlot =
                    nearbyPlot
                        |> Maybe.map
                            (\plot ->
                                { plotId = plot.id
                                , isBuilt = Dict.member plot.id model.builtPlots
                                }
                            )

                onBuildPlotMsg =
                    case nearbyPlot of
                        Just plot ->
                            let
                                existing =
                                    Dict.get plot.id model.builtPlots
                            in
                            OpenPlotBuilder
                                { plot = plot
                                , existingDoc = Maybe.map .doc existing
                                , existingBricks = Maybe.map .brickCount existing |> Maybe.withDefault 0
                                }

                        Nothing ->
                            BuildPlot
            in
            HUD.viewHud
                { progress = model.progress
                , course = model.course
                , state = model.state
                , cameraYaw = model.follow.yaw
                , cannonReady = model.cannonCooldown <= 0
                , touchShoot = model.touchShoot
                , audioMuted = model.audioMuted
                , musicMuted = model.musicMuted
                , tilt = model.tilt
                , toast =
                    if graphicsGaveUp model.graphics then
                        Just (T.graphicsFailed model.language)

                    else if model.graphics.lost then
                        Just (T.graphicsRestoring model.language)

                    else
                        Maybe.map Tuple.first model.toast
                , sailLevel = model.sailLevel
                , wind = conditions.wind
                , weather = Weather.label model.weather
                , flash = conditions.flash
                , hull = model.hull
                , hazards = { rocks = model.rockTimer > 0, pounding = model.seaStrain > poundingStrain }
                , language = model.language
                , isMobile = isMobileViewport model.tilt model.viewportWidth
                , canAnchor = Physics.canDropAnchor (intactWaypoints model) model.progress model.state
                , isAnchored = model.anchored
                , canLand = partyCanLand model
                , ashore = isAshore model
                , showHelp = model.showHelp
                , room =
                    maybeRoom
                        |> Maybe.map
                            (\room ->
                                { code = room.roomId
                                , link = QrShare.shareUrl model.shareBase (roomHash room.roomId)
                                , showQr = model.showRoomQr
                                , onToggleQr = ToggleRoomQr
                                , onCopyLink = CopyShareUrl
                                }
                            )
                , canTrade = harbourAtBoat /= Nothing
                , tradeModal = tradeModal
                , canBuildPlot = canBuildPlot
                , actions =
                    { onSteer = Steer
                    , onRaiseSail = RaiseSail
                    , onLowerSail = LowerSail
                    , onToggleMute = ToggleMute
                    , onToggleMusic = ToggleMusic
                    , onToggleHelp = ToggleHelp
                    , onRestart = callbacks.onRestartCourse
                    , onExit = callbacks.onReturnToShipyard
                    , onDropAnchor = DropAnchor
                    , onFire = FireCannons
                    , onLandParty = LandParty
                    , onReturnToShip = ReturnToShip
                    , onWalk = Walk
                    , onOpenTrade = OpenTrade
                    , onCloseTrade = CloseTrade
                    , onConfirmDefaultTrade = ConfirmDefaultTrade
                    , onBuyGood = BuyGood
                    , onSellGood = SellGood
                    , onBuildPlot = onBuildPlotMsg
                    }
                }
        , if graphicsGaveUp model.graphics then
            div [ Attr.class "absolute left-0 right-0 top-[52%] flex justify-center pointer-events-auto z-10" ]
                [ button
                    [ onClick callbacks.onReturnToShipyard
                    , Attr.class "px-4 h-11 rounded-xl bg-slate-800 border border-white/10 text-white font-bold"
                    , Attr.attribute "data-testid" "graphics-exit"
                    ]
                    [ text (T.backToBoats model.language) ]
                ]

          else
            text ""

        -- Hidden under the open room QR dialog, which sits in the HUD's
        -- lower layer: the roster would cover its QR code.
        , if model.showRoomQr then
            text ""

          else
            lobbyRoster model.language maybeRoom
        ]


{-| Who is in the room, while it waits in its lobby: every seat, with the
name of the player in it or an open seat. It sits above the start hint, and
in landscape between the steering and the sail buttons.
-}
lobbyRoster : Language -> Maybe RoomState -> Html SailMsg
lobbyRoster language maybeRoom =
    case maybeRoom of
        Just room ->
            case room.status of
                Lobby ->
                    div
                        [ Attr.class "absolute bottom-[296px] landscape:bottom-[84px] inset-x-0 z-30 px-3 landscape:px-[180px] pointer-events-none"
                        , Attr.attribute "data-testid" "lobby-roster"

                        -- Players taking or leaving seats are announced.
                        , Attr.attribute "role" "status"
                        ]
                        [ div [ Attr.class "flex flex-wrap items-center justify-center gap-1.5" ]
                            (List.map (rosterSeat language room) (List.range 1 room.maxPlayers))
                        ]

                _ ->
                    text ""

        Nothing ->
            text ""


rosterSeat : Language -> RoomState -> Int -> Html msg
rosterSeat language room slot =
    case List.filter (\p -> p.slot == slot) room.players |> List.head of
        Just p ->
            span
                [ Attr.class ("px-2 py-0.5 rounded-lg text-xs font-bold border truncate max-w-[9rem] bg-slate-950/70 " ++ Multiplayer.slotBadgeClass slot)
                , Attr.title (T.slotLabel language slot)
                ]
                [ text
                    (if slot == room.mySlot then
                        p.name ++ " " ++ T.you language

                     else
                        p.name
                    )
                ]

        Nothing ->
            span
                [ Attr.class "px-2 py-0.5 rounded-lg text-xs font-semibold border border-dashed border-slate-700 bg-slate-950/60 text-slate-400"
                , Attr.title (T.slotLabel language slot)
                ]
                [ text (T.slotOpen language slot) ]
