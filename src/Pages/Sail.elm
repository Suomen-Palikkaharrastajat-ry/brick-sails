module Pages.Sail exposing
    ( BuiltPlot
    , PlayerTwo
    , PlotBuildRequest
    , SailModel
    , SailMsg(..)
    , applyBuiltPlot
    , cannonTargets
    , cannonTargetsFor
    , captureSnapshot
    , connectionPadAction
    , enableHotSeat
    , ensureRenderMeshes
    , graphicsGaveUp
    , initSail
    , leaveRoom
    , multiplayerTelemetry
    , nextHotSeatMerged
    , restoreSnapshot
    , setBuildingFlags
    , setCannons2
    , setConnection
    , setDifficulty
    , setDynamicSplit
    , setFourthFraming
    , setGamepad
    , setGamepad2
    , setMusicMuted
    , setPvpShooting
    , setQuality
    , setQualityMode
    , setSafeMode
    , setShareBase
    , setUnsinkableHull
    , stepDownQuality
    , subscriptions
    , update
    , viewSail
    , viewSailWithBuilders
    , worldSceneForPlotBuilder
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

A resilient room (`setConnection`) adds the connection banner across the top
(`viewConnectionBanner`: the host lost or the room being taken over, both
with Continue solo and Leave, or the room reconnecting), greys a dropped crewmate's seat in
the roster, and announces a change of host with an iconized HUD toast. A
change of host changes the room's `role` but keeps this page's seat
(`mySlot`), so the faction, course and progress of the voyage stay.

-}

import Browser.Dom as Dom
import Browser.Events
import Dict exposing (Dict)
import FeatherIcons
import Game.BrickProps as BrickProps
import Game.FrameGuard as FrameGuard exposing (FrameGuard)
import Game.Gamepad as Gamepad
import Game.GraphicsLoss as GraphicsLoss exposing (Graphics)
import Game.Multiplayer as Multiplayer exposing (Role(..), RoomState, RoomStatus(..))
import Game.MultiplayerUI as MultiplayerUI
import Game.Ports as GamePorts
import Game.Quality exposing (QualityMode(..), QualityTier(..))
import Game.XboxHints as XboxHints exposing (Button(..))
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
import Sails.Quality as Quality
import Sails.Render as Render exposing (RenderBoat)
import Sails.Scenery as Scenery
import Sails.ShipMesh exposing (Muzzle, ShipMesh)
import Sails.Sound as Sound exposing (Sound)
import Sails.Structures as Structures
import Sails.TiltPitch as TiltPitch
import Sails.Toast as Toast exposing (Toast)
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
import Time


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
    , -- The connection of a resilient room (`setConnection`), for the
      -- connection banner, the greyed roster seats and the change-of-host
      -- toasts, and the time now (`Time.posixToMillis`) for the banner's
      -- countdown while the host is lost.
      connection : Multiplayer.Connection
    , connectionNowMs : Float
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
    , toast : Maybe ( Toast, Float )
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
    , tradeCursor : Int
    , builtPlots : Dict String BuiltPlot
    , qualityMode : QualityMode
    , quality : QualityTier
    , frameMonitor : Quality.FrameMonitor
    , fourthFraming : Bool
    , pvpShooting : Bool
    , dynamicSplit : Bool
    , unsinkableHull : Bool
    , player2 : Maybe PlayerTwo
    , hotSeatMerged : Bool
    , sharedFollow : Follow
    , p1Building : Bool
    , p2Building : Bool
    }


{-| Player 2's independent ship, ashore party, trade cursor, and input state
during local 2-player hot-seat voyages.
-}
type alias PlayerTwo =
    { boat : Boat
    , state : SailingState
    , follow : Follow
    , hull : Hull
    , sailLevel : Int
    , anchored : Bool
    , landParty : Party
    , band : Maybe LandParty.Band
    , tradeOpen : Bool
    , tradeCursor : Int
    , cannonCooldown : Float
    , cannons : List Muzzle
    , combatTurnTarget : Maybe Float
    , keyLeft : Bool
    , keyRight : Bool
    , keyWalkForward : Bool
    , keyWalkBack : Bool
    , touchLeft : Bool
    , touchRight : Bool
    , touchWalk : Bool
    , rockTimer : Float
    , seaStrain : Float
    , gamepad : Gamepad.State
    , toast : Maybe ( Toast, Float )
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
    | UpdateMultiplayerConnection Multiplayer.Connection
    | ConnectionClock Float
    | ContinueSolo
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
    | OpenPlotBuilderP2 PlotBuildRequest
    | GamepadInputP2 Gamepad.State Gamepad.Edges
    | P2Steer Side Bool
    | P2DropAnchor
    | P2FireCannons
    | P2PointerFire { x : Float, y : Float, pointerType : String }
    | P2RaiseSail
    | P2LowerSail
    | P2LandParty
    | P2ReturnToShip
    | P2Walk Bool
    | P2OpenTrade
    | P2CloseTrade
    | P2ConfirmDefaultTrade
    | P2BuyGood Trading.Good
    | P2SellGood Trading.Good
    | P2BuildPlot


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
    , p2Position : Maybe Vec3
    , p2Hit : Bool
    , p2Hull : Hull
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

        withOwn =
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
    in
    case ( args.p2Hit, args.p2Position ) of
        ( True, Just p2Pos ) ->
            DamageMarks.hit (shipMarkKey 2)
                (shipMarkAt shipHitRadius p2Pos)
                (if Hull.wrecked args.p2Hull then
                    0

                 else
                    Hull.percent args.p2Hull
                )
                100
                withOwn

        _ ->
            withOwn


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
    , connection = Multiplayer.emptyConnection
    , connectionNowMs = 0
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
    , tradeCursor = 0
    , builtPlots = Dict.empty
    , qualityMode = Auto
    , quality =
        Quality.initialTier
            { safeMode = False
            , isMobile = isMobileViewport tilt width
            , detected = Nothing
            }
    , frameMonitor = Quality.initMonitor
    , fourthFraming = False
    , pvpShooting = True
    , dynamicSplit = True
    , unsinkableHull = False
    , player2 = Nothing
    , hotSeatMerged = False
    , sharedFollow = follow
    , p1Building = False
    , p2Building = False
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


{-| The connection of the room (`Game.Ports.multiplayerConnectionChanged`).
A new change of host (`connection.change`: this page hosts the room now,
another player does, or a reloaded host rejoined the crew) shows its
iconized HUD toast. Nothing else of the voyage changes: the faction, the
course and the progress all come from the seat (`mySlot`), which a change of
host keeps.
-}
setConnection : Multiplayer.Connection -> SailModel -> SailModel
setConnection connection model =
    let
        toast =
            if ( connection.change, connection.changeName ) /= ( model.connection.change, model.connection.changeName ) then
                case Toast.roleChange connection of
                    Just announced ->
                        Just ( announced, 3.0 )

                    Nothing ->
                        model.toast

            else
                model.toast
    in
    { model | connection = connection, toast = toast }


{-| The voyage out of its room (the room's state said no room): no room
and no connection, so no banner, no greyed seat and no clock; no toast.
-}
leaveRoom : SailModel -> SailModel
leaveRoom model =
    { model | multiplayer = Nothing, connection = Multiplayer.emptyConnection }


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


{-| Apply the player's graphics quality mode (`Auto` or `Fixed`) and resolved
tier, resetting the frame guard ceiling and hitch monitor.
-}
setQualityMode : QualityMode -> QualityTier -> SailModel -> SailModel
setQualityMode mode tier model =
    let
        ceiling =
            (Quality.settings tier).renderScaleCeiling
    in
    { model
        | qualityMode = mode
        , quality = tier
        , frameGuard = FrameGuard.limit ceiling FrameGuard.init
        , frameMonitor = Quality.initMonitor
    }


{-| Step graphics quality down one tier (e.g. from JS heap/mesh pressure or
frame hitches) and notify `main.js` if the tier changed. No-op when a fixed
quality mode is selected.
-}
stepDownQuality : SailModel -> ( SailModel, Cmd msg )
stepDownQuality model =
    if not (Quality.isAdaptive model.qualityMode) then
        ( model, Cmd.none )

    else
        let
            nextTier =
                Quality.stepDown model.quality
        in
        if nextTier /= model.quality then
            ( setQuality nextTier model
            , GamePorts.qualityTierChanged (Quality.toString nextTier)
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
        , player2 =
            Maybe.map
                (\p2 ->
                    { p2
                        | keyLeft = False
                        , keyRight = False
                        , keyWalkForward = False
                        , keyWalkBack = False
                        , touchLeft = False
                        , touchRight = False
                        , touchWalk = False
                        , gamepad = Gamepad.empty
                        , combatTurnTarget = Nothing
                    }
                )
                model.player2
    }


releaseP2SteerButtons : PlayerTwo -> PlayerTwo
releaseP2SteerButtons p2 =
    { p2 | touchLeft = False, touchRight = False }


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


{-| Set Player 2's current gamepad snapshot on a newly opened hot-seat voyage.
-}
setGamepad2 : Gamepad.State -> SailModel -> SailModel
setGamepad2 pad model =
    { model | player2 = Maybe.map (\p2 -> { p2 | gamepad = pad }) model.player2 }


{-| Enable or disable rule-of-fourths camera framing (`first`/`last` fourth) for
both Player 1 and any Player 2 split-screen follow camera.
-}
setFourthFraming : Bool -> SailModel -> SailModel
setFourthFraming enabled model =
    { model
        | fourthFraming = enabled
        , follow = CameraRig.setFourthFraming enabled model.follow
        , player2 = Maybe.map (\p2 -> { p2 | follow = CameraRig.setFourthFraming enabled p2.follow }) model.player2
    }


{-| Enable or disable player-vs-player (P2P) cannon targeting and hits.
-}
setPvpShooting : Bool -> SailModel -> SailModel
setPvpShooting enabled model =
    { model | pvpShooting = enabled }


{-| Enable or disable automatic proximity merge/split of 2-player hot-seat
viewports (`False` forces side-by-side split viewports at all distances).
-}
setDynamicSplit : Bool -> SailModel -> SailModel
setDynamicSplit enabled model =
    { model
        | dynamicSplit = enabled
        , hotSeatMerged = model.hotSeatMerged && enabled
    }


{-| Enable or disable Unsinkable Hull (kid / explorer mode): prevents ship
damage from ever dropping to a shipwreck.
-}
setUnsinkableHull : Bool -> SailModel -> SailModel
setUnsinkableHull enabled model =
    { model | unsinkableHull = enabled }


{-| Update Player 2's built cannon muzzle list once its ship mesh settles.
-}
setCannons2 : List Muzzle -> SailModel -> SailModel
setCannons2 cannons model =
    { model | player2 = Maybe.map (\p2 -> { p2 | cannons = cannons }) model.player2 }


{-| Update flags indicating whether each hot-seat player currently has an
embedded plot builder open. Opening either builder forces split-screen mode.
-}
setBuildingFlags : Bool -> Bool -> SailModel -> SailModel
setBuildingFlags p1 p2 model =
    { model
        | p1Building = p1
        , p2Building = p2
        , hotSeatMerged =
            if p1 || p2 then
                False

            else
                model.hotSeatMerged
    }


{-| Decide whether 2-player hot-seat screens should be merged (one shared
viewport framing both players) or split into two independent halves, using
distance hysteresis (`merge <= 35 m`, `split >= 52 m`) plus `forceSplit` when
either player has a plot builder, trade modal, help overlay, or mismatched
shipwreck state.
-}
nextHotSeatMerged : { currentlyMerged : Bool, forceSplit : Bool, separation : Float } -> Bool
nextHotSeatMerged { currentlyMerged, forceSplit, separation } =
    if forceSplit then
        False

    else if currentlyMerged then
        separation < 52.0

    else
        separation <= 35.0


{-| Enable 2-player local hot-seat split-screen on a voyage, giving Player 2
an independent boat offset abeam of Player 1 and shared sea/land world state.
Players start side by side in merged screen mode and split dynamically when
they sail or walk apart.
-}
enableHotSeat : Boat -> SailModel -> SailModel
enableHotSeat p2Boat model =
    let
        p1Pos =
            Vec3.toRecord model.state.position

        hRad =
            degrees model.state.heading

        p2Start =
            vec3 (p1Pos.x + 7.5 * sin hRad) p1Pos.y (p1Pos.z + 7.5 * cos hRad)

        initState =
            Physics.initSailingState model.course

        p2State =
            { initState | position = p2Start, heading = model.state.heading }

        p2Follow =
            CameraRig.initFollow p2State.position p2State.heading
                |> CameraRig.setFourthFraming model.fourthFraming

        midStart =
            vec3 ((p1Pos.x + Vec3.getX p2Start) * 0.5) 0 ((p1Pos.z + Vec3.getZ p2Start) * 0.5)

        existingPad =
            model.player2 |> Maybe.map .gamepad |> Maybe.withDefault Gamepad.empty

        existingCannons =
            model.player2 |> Maybe.map .cannons |> Maybe.withDefault []
    in
    { model
        | hotSeatMerged = model.dynamicSplit
        , sharedFollow = CameraRig.initFollow midStart model.state.heading
        , player2 =
            Just
                { boat = p2Boat
                , state = p2State
                , follow = p2Follow
                , hull = Hull.fresh
                , sailLevel = Physics.defaultSailLevel
                , anchored = False
                , landParty = LandParty.aboard
                , band = Nothing
                , tradeOpen = False
                , tradeCursor = 0
                , cannonCooldown = 0
                , cannons = existingCannons
                , combatTurnTarget = Nothing
                , keyLeft = False
                , keyRight = False
                , keyWalkForward = False
                , keyWalkBack = False
                , touchLeft = False
                , touchRight = False
                , touchWalk = False
                , rockTimer = 0
                , seaStrain = 0
                , gamepad = existingPad
                , toast = Nothing
                }
    }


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


{-| What the cannons choose among for `shooterSlot` at `fromPos`.

In 2-player hot-seat mode, NPC ships in cannon range are prioritized before
the other player: hostile NPCs (pirates and the ghost ship) first, then peaceful
NPC ships, and only when no NPC ships are in range (and `pvpShooting` is
enabled) is the other local player auto-selected. In 1-player/online mode,
hostile foes and online rivals (`when pvpShooting`) take priority over peaceful
traffic and structures.

-}
cannonTargetsFor : Int -> Vec3 -> SailModel -> List Vec3
cannonTargetsFor shooterSlot fromPos model =
    let
        pirates =
            afloatPirates model |> List.map (Tuple.second >> .position)

        ghost =
            if GhostShip.canTarget model.ghostShip then
                [ model.ghostShip.state.position ]

            else
                []

        hostileNpcs =
            pirates ++ ghost

        peacefulNpcs =
            List.map (Tuple.second >> .position) (trafficNow model)

        remotes =
            if model.pvpShooting then
                remotePlayers model |> List.map .position

            else
                []

        localOpponent =
            if not model.pvpShooting then
                []

            else
                case model.player2 of
                    Just p2 ->
                        if shooterSlot == mySlot model then
                            if not (Hull.wrecked p2.hull) then
                                [ p2.state.position ]

                            else
                                []

                        else if not (Hull.wrecked model.hull) then
                            [ model.state.position ]

                        else
                            []

                    Nothing ->
                        []

        structuresAndPiers =
            Structures.pierAims Nothing (Harbours.intactFrom model.harbourDamage model.harbourFootprints)
                ++ List.map Structures.aimPoint (Structures.standing model.structures)

        inRange pos =
            Physics.horizontalDistance fromPos pos <= Physics.cannonRange
    in
    if model.player2 /= Nothing then
        if List.any inRange hostileNpcs then
            hostileNpcs

        else if List.any inRange peacefulNpcs then
            peacefulNpcs

        else if List.any inRange localOpponent then
            localOpponent

        else
            Structures.cannonTargets fromPos (hostileNpcs ++ localOpponent) (peacefulNpcs ++ structuresAndPiers)

    else
        Structures.cannonTargets fromPos
            (hostileNpcs ++ remotes)
            (peacefulNpcs ++ structuresAndPiers)


cannonTargets : SailModel -> List Vec3
cannonTargets model =
    cannonTargetsFor (mySlot model) model.state.position model


steerInputP2 : PlayerTwo -> Float
steerInputP2 p2 =
    let
        touch =
            if p2.touchRight && not p2.touchLeft then
                1

            else if p2.touchLeft && not p2.touchRight then
                -1

            else
                0

        keys =
            if p2.keyRight && not p2.keyLeft then
                1

            else if p2.keyLeft && not p2.keyRight then
                -1

            else
                0

        padSteer =
            Gamepad.steer p2.gamepad
    in
    if touch /= 0 then
        touch

    else if keys /= 0 then
        keys

    else if abs padSteer > 0.01 then
        padSteer

    else
        case p2.combatTurnTarget of
            Just targetH ->
                let
                    rawErr =
                        targetH - p2.state.heading

                    err =
                        rawErr - 360.0 * toFloat (floor ((rawErr + 180.0) / 360.0))
                in
                clamp -1 1 (err / 25.0)

            Nothing ->
                0


isP2Ashore : PlayerTwo -> Bool
isP2Ashore p2 =
    case p2.landParty of
        Ashore _ ->
            True

        Aboard ->
            False


{-| Pick the most relevant world point-of-interest near `boatState` / `party` for
rule-of-fourths camera framing (`first`/`last` fourth): ashore bands, island X
marks, boat or plots on foot; hostile pirates/ghost ship, next unvisited harbour
buoy, or nearby islands at sea.
-}
framingInterestFor : SailModel -> Party -> Maybe LandParty.Band -> SailingState -> Maybe Vec3
framingInterestFor model party maybeBand boatState =
    let
        nearestWithin : Float -> Vec3 -> List Vec3 -> Maybe Vec3
        nearestWithin maxDist origin points =
            points
                |> List.map (\pt -> ( Vec3.distance origin pt, pt ))
                |> List.filter (\( d, _ ) -> d <= maxDist)
                |> List.sortBy Tuple.first
                |> List.head
                |> Maybe.map Tuple.second
    in
    case party of
        Ashore shore ->
            let
                bandTargets =
                    maybeBand
                        |> Maybe.map .pirates
                        |> Maybe.withDefault []

                treasureTargets =
                    model.landTreasures
                        |> List.filter (\t -> t.island == shore.island && not (List.member t.id model.progress.landFound))
                        |> List.map .position

                plotTargets =
                    model.islandMeshes
                        |> List.concatMap .plots
                        |> List.filter (\p -> p.island == shore.island)
                        |> List.map (\p -> vec3 p.spot.x p.spot.y p.spot.z)
            in
            case nearestWithin 160.0 shore.position bandTargets of
                Just pt ->
                    Just pt

                Nothing ->
                    case nearestWithin 200.0 shore.position treasureTargets of
                        Just pt ->
                            Just pt

                        Nothing ->
                            if shore.stage == Returning then
                                Just boatState.position

                            else
                                nearestWithin 160.0 shore.position plotTargets

        Aboard ->
            let
                foeTargets =
                    (afloatPirates model |> List.map (Tuple.second >> .position))
                        ++ (if GhostShip.canTarget model.ghostShip then
                                [ model.ghostShip.state.position ]

                            else
                                []
                           )

                unvisitedHarbours =
                    model.course.waypoints
                        |> List.filter (\wp -> not (List.member wp.index model.progress.harboursVisited))
                        |> List.map .position

                islandCenters =
                    model.course.islands
                        |> List.map (\isl -> vec3 isl.x 0 isl.z)
            in
            case nearestWithin 95.0 boatState.position foeTargets of
                Just pt ->
                    Just pt

                Nothing ->
                    case nearestWithin 1200.0 boatState.position unvisitedHarbours of
                        Just pt ->
                            Just pt

                        Nothing ->
                            nearestWithin 120.0 boatState.position islandCenters


p2LandingFacts : SailModel -> PlayerTwo -> LandParty.LandingFacts
p2LandingFacts model p2 =
    { racing = not (Hull.wrecked p2.hull)
    , anchored = p2.anchored
    , wrecked = Hull.wrecked p2.hull
    , boat = p2.state.position
    , island = LandParty.landingIsland model.course.islands p2.state.position |> Maybe.map Tuple.second
    }


p2CanLand : SailModel -> PlayerTwo -> Bool
p2CanLand model p2 =
    p2.landParty == Aboard && LandParty.canLand (p2LandingFacts model p2)


intactHarbourAtState : SailModel -> Bool -> SailingState -> Maybe Waypoint
intactHarbourAtState model isAnchored state =
    if isAnchored then
        Physics.harbourAt model.course state
            |> Maybe.andThen
                (\wp ->
                    if Harbours.isWrecked model.harbourDamage wp.index then
                        Nothing

                    else
                        Just wp
                )

    else
        Nothing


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
            not (List.member key [ "KeyH", "Slash", "QuestionMark", "KeyM", "Escape" ])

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

        UpdateMultiplayerConnection _ ->
            False

        ConnectionClock _ ->
            False

        ContinueSolo ->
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

        OpenPlotBuilderP2 _ ->
            False

        GamepadInputP2 _ _ ->
            True

        P2Steer _ down ->
            down

        P2DropAnchor ->
            True

        P2FireCannons ->
            True

        P2PointerFire _ ->
            True

        P2RaiseSail ->
            True

        P2LowerSail ->
            True

        P2LandParty ->
            True

        P2ReturnToShip ->
            True

        P2Walk down ->
            down

        P2OpenTrade ->
            False

        P2CloseTrade ->
            False

        P2ConfirmDefaultTrade ->
            False

        P2BuyGood _ ->
            False

        P2SellGood _ ->
            False

        P2BuildPlot ->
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

        ensured1 =
            model.islandMeshes
                |> IslandMesh.ensureNearShells (World.islandPalette model.course.map) studRange eye

        ensured2 =
            case model.player2 of
                Just p2 ->
                    let
                        eye2 =
                            (CameraRig.followView p2.follow).eye
                    in
                    IslandMesh.ensureNearShells (World.islandPalette model.course.map) studRange eye2 ensured1

                Nothing ->
                    ensured1
    in
    { model | islandMeshes = ensured2 }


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
                    ( nextModel, qualityCmd ) =
                        if Quality.isAdaptive model.qualityMode then
                            let
                                nextGuard =
                                    FrameGuard.record dtMs model.frameGuard

                                renderScale =
                                    toFloat (FrameGuard.scaled nextGuard 1000) / 1000

                                ( nextMonitor, shouldStepDown ) =
                                    Quality.recordFrame dtMs renderScale model.frameMonitor

                                nextModel0 =
                                    { model | frameGuard = nextGuard, frameMonitor = nextMonitor }
                            in
                            if shouldStepDown then
                                stepDownQuality nextModel0

                            else
                                ( nextModel0, Cmd.none )

                        else
                            ( model, Cmd.none )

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
                    if Quality.isAdaptive model.qualityMode && lostModel0.quality /= Low then
                        ( setQuality Low lostModel0, GamePorts.qualityTierChanged (Quality.toString Low) )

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

        GamepadInputP2 padState edges ->
            handleGamepadInputP2 padState edges model

        P2Steer side down ->
            case model.player2 of
                Just p2 ->
                    if down && not (isP2Ashore p2) && p2.anchored then
                        ( model, Cmd.none )

                    else
                        let
                            updatedP2 =
                                case side of
                                    Left ->
                                        { p2 | touchLeft = down }

                                    Right ->
                                        { p2 | touchRight = down }
                        in
                        ( { model | player2 = Just updatedP2 }, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        P2RaiseSail ->
            case model.player2 of
                Just p2 ->
                    if isP2Ashore p2 then
                        ( model, Cmd.none )

                    else
                        ( { model | player2 = Just { p2 | sailLevel = stepSailLevel 1 p2.sailLevel } }, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        P2LowerSail ->
            case model.player2 of
                Just p2 ->
                    if isP2Ashore p2 then
                        ( model, Cmd.none )

                    else
                        ( { model | player2 = Just { p2 | sailLevel = stepSailLevel -1 p2.sailLevel } }, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        P2DropAnchor ->
            case model.player2 of
                Just p2 ->
                    if isP2Ashore p2 then
                        ( model, Cmd.none )

                    else if p2.anchored then
                        ( { model
                            | player2 =
                                Just
                                    { p2
                                        | anchored = False
                                        , sailLevel = Physics.defaultSailLevel
                                        , tradeOpen = False
                                        , toast = Just ( Toast.AnchorWeighed, 1.5 )
                                    }
                          }
                        , sfx Sound.AnchorWeigh
                        )

                    else if Physics.canDropAnchor (intactWaypoints model) model.progress p2.state then
                        let
                            ( newProgress, passed ) =
                                Physics.dropAnchorProgress (intactWaypoints model) p2.state model.progress

                            s =
                                p2.state

                            stoppedState =
                                { s | speed = 0 }

                            passedToast =
                                case passed of
                                    Just _ ->
                                        Just ( Toast.HarbourDocked (List.length newProgress.harboursVisited) (List.length model.course.waypoints) Coins.harbourDocked, 2.0 )

                                    Nothing ->
                                        Nothing
                        in
                        ( { model
                            | progress = newProgress
                            , player2 =
                                Just
                                    ({ p2
                                        | state = stoppedState
                                        , sailLevel = 0
                                        , anchored = True
                                        , toast = passedToast
                                     }
                                        |> releaseP2SteerButtons
                                    )
                          }
                        , Cmd.batch
                            (sfx Sound.AnchorDrop
                                :: (case passed of
                                        Just _ ->
                                            [ sfx (Sound.Coins Coins.harbourDocked), sfx Sound.Bell ]

                                        Nothing ->
                                            []
                                   )
                            )
                        )

                    else
                        let
                            s =
                                p2.state
                        in
                        ( { model
                            | player2 =
                                Just
                                    ({ p2
                                        | anchored = True
                                        , sailLevel = 0
                                        , state = { s | speed = 0 }
                                        , toast = Just ( Toast.AnchorDropped, 1.5 )
                                     }
                                        |> releaseP2SteerButtons
                                    )
                          }
                        , sfx Sound.AnchorDrop
                        )

                Nothing ->
                    ( model, Cmd.none )

        P2FireCannons ->
            case model.player2 of
                Just p2 ->
                    if isP2Ashore p2 then
                        ( model, Cmd.none )

                    else
                        fireP2Cannons (CannonPick.allCannons p2.cannons) False model p2

                Nothing ->
                    ( model, Cmd.none )

        P2PointerFire tap ->
            case model.player2 of
                Just p2 ->
                    if isP2Ashore p2 then
                        ( model, Cmd.none )

                    else
                        let
                            splitW =
                                if model.viewportWidth >= model.viewportHeight then
                                    max 1 (model.viewportWidth // 2)

                                else
                                    model.viewportWidth

                            splitH =
                                if model.viewportWidth >= model.viewportHeight then
                                    model.viewportHeight

                                else
                                    max 1 (model.viewportHeight // 2)

                            localX =
                                if model.viewportWidth >= model.viewportHeight then
                                    tap.x - toFloat splitW

                                else
                                    tap.x

                            localY =
                                if model.viewportWidth >= model.viewportHeight then
                                    tap.y

                                else
                                    tap.y - toFloat splitH
                        in
                        case CannonPick.tapCandidates (CameraRig.followView p2.follow) splitW splitH p2.state p2.cannons { x = localX, y = localY } of
                            [] ->
                                ( model, Cmd.none )

                            candidates ->
                                fireP2Cannons candidates True model p2

                Nothing ->
                    ( model, Cmd.none )

        P2LandParty ->
            case model.player2 of
                Just p2 ->
                    case ( p2.landParty, LandParty.landingIsland model.course.islands p2.state.position ) of
                        ( Aboard, Just ( index, isl ) ) ->
                            if LandParty.canLand (p2LandingFacts model p2) then
                                let
                                    shore =
                                        landOn index isl p2.state.position
                                in
                                ( { model
                                    | player2 =
                                        Just { p2 | landParty = Ashore shore, band = Just LandParty.newBand, tradeOpen = False }
                                  }
                                , Cmd.none
                                )

                            else
                                ( model, Cmd.none )

                        _ ->
                            ( model, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        P2ReturnToShip ->
            case model.player2 of
                Just p2 ->
                    case p2.landParty of
                        Ashore shore ->
                            case ( shore.stage, List.head (List.drop shore.island model.course.islands) ) of
                                ( OnFoot, Just isl ) ->
                                    ( { model
                                        | player2 =
                                            Just
                                                ({ p2
                                                    | landParty = Ashore (LandParty.startReturn isl p2.state.position shore)
                                                    , keyWalkForward = False
                                                    , keyWalkBack = False
                                                    , touchWalk = False
                                                 }
                                                    |> releaseP2SteerButtons
                                                )
                                      }
                                    , Cmd.none
                                    )

                                _ ->
                                    ( model, Cmd.none )

                        Aboard ->
                            ( model, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        P2Walk down ->
            case model.player2 of
                Just p2 ->
                    ( { model | player2 = Just { p2 | touchWalk = down && isP2Ashore p2 } }, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        P2OpenTrade ->
            case model.player2 of
                Just p2 ->
                    if intactHarbourAtState model p2.anchored p2.state /= Nothing then
                        ( { model | player2 = Just { p2 | tradeOpen = True, tradeCursor = 0 } }, Cmd.none )

                    else
                        ( model, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        P2CloseTrade ->
            case model.player2 of
                Just p2 ->
                    ( { model | player2 = Just { p2 | tradeOpen = False } }, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        P2ConfirmDefaultTrade ->
            case model.player2 of
                Just p2 ->
                    case intactHarbourAtState model p2.anchored p2.state of
                        Just wp ->
                            let
                                mapSeed =
                                    model.course.map.seed

                                offer =
                                    Trading.defaultOffer mapSeed wp.index model.trading model.progress.coins

                                applyRes res =
                                    case res of
                                        Just ( nextTrading, nextCoins ) ->
                                            let
                                                progress =
                                                    model.progress
                                            in
                                            ( { model
                                                | trading = nextTrading
                                                , progress = { progress | coins = nextCoins }
                                                , player2 = Just { p2 | tradeOpen = False }
                                              }
                                            , Cmd.none
                                            )

                                        Nothing ->
                                            ( { model | player2 = Just { p2 | tradeOpen = False } }, Cmd.none )
                            in
                            case offer of
                                Trading.Buy good _ ->
                                    applyRes (Trading.buy mapSeed wp.index good model.trading model.progress.coins)

                                Trading.Sell good _ ->
                                    applyRes (Trading.sell mapSeed wp.index good model.trading model.progress.coins)

                                Trading.Close ->
                                    ( { model | player2 = Just { p2 | tradeOpen = False } }, Cmd.none )

                        Nothing ->
                            ( { model | player2 = Just { p2 | tradeOpen = False } }, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        P2BuyGood good ->
            case model.player2 of
                Just p2 ->
                    case intactHarbourAtState model p2.anchored p2.state of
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
                            ( { model | player2 = Just { p2 | tradeOpen = False } }, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        P2SellGood good ->
            case model.player2 of
                Just p2 ->
                    case intactHarbourAtState model p2.anchored p2.state of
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
                            ( { model | player2 = Just { p2 | tradeOpen = False } }, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        P2BuildPlot ->
            case model.player2 of
                Just p2 ->
                    openNearbyPlotBuilderFor OpenPlotBuilderP2 p2.landParty model

                Nothing ->
                    ( model, Cmd.none )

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
                    , toast = Just ( Toast.AnchorWeighed, 1.5 )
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
                                Just ( Toast.HarbourDocked (List.length newProgress.harboursVisited) (List.length model.course.waypoints) Coins.harbourDocked, 2.0 )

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
                    , toast = Just ( Toast.AnchorDropped, 1.5 )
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
            case model.player2 of
                Nothing ->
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

                        "QuestionMark" ->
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
                            if isAshore model then
                                update ReturnToShip model

                            else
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

                Just p2 ->
                    if model.p1Building && isP1Key key then
                        ( model, Cmd.none )

                    else if model.p2Building && isP2Key key then
                        ( model, Cmd.none )

                    else
                        case key of
                            -- P1 keys (WASD + Q/E + Space + F + L + T + P)
                            "KeyA" ->
                                ( { model | keyLeft = True }, Cmd.none )

                            "KeyD" ->
                                ( { model | keyRight = True }, Cmd.none )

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

                            "KeyQ" ->
                                update LowerSail model

                            "KeyE" ->
                                update RaiseSail model

                            "Space" ->
                                update DropAnchor model

                            "KeyB" ->
                                update DropAnchor model

                            "KeyF" ->
                                update FireCannons model

                            "KeyL" ->
                                if isAshore model then
                                    update ReturnToShip model

                                else
                                    update LandParty model

                            "KeyT" ->
                                if model.tradeOpen then
                                    update CloseTrade model

                                else
                                    update OpenTrade model

                            "KeyP" ->
                                openNearbyPlotBuilder model

                            -- P2 keys (Arrows + Comma/Period + ShiftRight + Enter + Slash + Quote)
                            "ArrowLeft" ->
                                ( { model | player2 = Just { p2 | keyLeft = True } }, Cmd.none )

                            "ArrowRight" ->
                                ( { model | player2 = Just { p2 | keyRight = True } }, Cmd.none )

                            "ArrowUp" ->
                                if isP2Ashore p2 then
                                    ( { model | player2 = Just { p2 | keyWalkForward = True } }, Cmd.none )

                                else
                                    update P2RaiseSail model

                            "ArrowDown" ->
                                if isP2Ashore p2 then
                                    ( { model | player2 = Just { p2 | keyWalkBack = True } }, Cmd.none )

                                else
                                    update P2LowerSail model

                            "Comma" ->
                                update P2LowerSail model

                            "Period" ->
                                update P2RaiseSail model

                            "ShiftRight" ->
                                update P2DropAnchor model

                            "Enter" ->
                                if Hull.wrecked model.hull && Hull.wrecked p2.hull then
                                    update RestartCourse model

                                else
                                    update P2FireCannons model

                            "Slash" ->
                                if isP2Ashore p2 then
                                    update P2ReturnToShip model

                                else
                                    update P2LandParty model

                            "Quote" ->
                                if p2.tradeOpen then
                                    update P2CloseTrade model

                                else
                                    update P2OpenTrade model

                            -- Shared meta keys
                            "QuestionMark" ->
                                update ToggleHelp model

                            "KeyH" ->
                                update ToggleHelp model

                            "KeyM" ->
                                update ToggleMute model

                            "KeyN" ->
                                update ToggleMusic model

                            "KeyR" ->
                                update RestartCourse model

                            "Escape" ->
                                if model.showHelp then
                                    update ToggleHelp model

                                else if model.showRoomQr then
                                    update ToggleRoomQr model

                                else if model.tradeOpen then
                                    update CloseTrade model

                                else if p2.tradeOpen then
                                    update P2CloseTrade model

                                else
                                    ( model, Cmd.none )

                            _ ->
                                ( model, Cmd.none )

        KeyUp key ->
            case model.player2 of
                Nothing ->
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

                Just p2 ->
                    case key of
                        "KeyA" ->
                            ( { model | keyLeft = False }, Cmd.none )

                        "KeyD" ->
                            ( { model | keyRight = False }, Cmd.none )

                        "KeyW" ->
                            ( { model | keyWalkForward = False }, Cmd.none )

                        "KeyS" ->
                            ( { model | keyWalkBack = False }, Cmd.none )

                        "ArrowLeft" ->
                            ( { model | player2 = Just { p2 | keyLeft = False } }, Cmd.none )

                        "ArrowRight" ->
                            ( { model | player2 = Just { p2 | keyRight = False } }, Cmd.none )

                        "ArrowUp" ->
                            ( { model | player2 = Just { p2 | keyWalkForward = False } }, Cmd.none )

                        "ArrowDown" ->
                            ( { model | player2 = Just { p2 | keyWalkBack = False } }, Cmd.none )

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
                        |> setFourthFraming model.fourthFraming
                        |> setPvpShooting model.pvpShooting
                        |> setDynamicSplit model.dynamicSplit
                        |> setUnsinkableHull model.unsinkableHull

                baseRestart =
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
                        |> withSea (model.run + 1)

                restarted =
                    case model.player2 of
                        Just p2 ->
                            baseRestart
                                |> enableHotSeat p2.boat
                                |> setGamepad2 p2.gamepad
                                |> setCannons2 p2.cannons

                        Nothing ->
                            baseRestart
            in
            ( restarted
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

        UpdateMultiplayerConnection connection ->
            ( setConnection connection model
            , if connection.deadlineMs /= Nothing then
                Task.perform (Time.posixToMillis >> toFloat >> ConnectionClock) Time.now

              else
                Cmd.none
            )

        ConnectionClock nowMs ->
            ( { model | connectionNowMs = nowMs }, Cmd.none )

        ContinueSolo ->
            -- Leave the room but sail on alone: the room's next state (no
            -- room) clears `multiplayer` (`Main`), and the voyage goes on.
            ( model, GamePorts.leaveMultiplayerRoom () )

        ReturnToShipyard ->
            ( model, Cmd.none )

        NewMap ->
            ( model, Cmd.none )

        OpenTrade ->
            if intactHarbourAt model /= Nothing then
                ( { model | tradeOpen = True, tradeCursor = 0 }, Cmd.none )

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

        OpenPlotBuilderP2 _ ->
            ( model, Cmd.none )


isP1Key : String -> Bool
isP1Key key =
    List.member key [ "KeyA", "KeyD", "KeyW", "KeyS", "KeyQ", "KeyE", "Space", "KeyB", "KeyF", "KeyL", "KeyT", "KeyP" ]


isP2Key : String -> Bool
isP2Key key =
    List.member key [ "ArrowLeft", "ArrowRight", "ArrowUp", "ArrowDown", "Comma", "Period", "ShiftRight", "Enter", "Slash", "Quote" ]


openNearbyPlotBuilder : SailModel -> ( SailModel, Cmd SailMsg )
openNearbyPlotBuilder model =
    openNearbyPlotBuilderFor OpenPlotBuilder model.landParty model


openNearbyPlotBuilderFor : (PlotBuildRequest -> SailMsg) -> Party -> SailModel -> ( SailModel, Cmd SailMsg )
openNearbyPlotBuilderFor ctor party model =
    case party of
        Ashore shore ->
            case LandParty.nearbyPlot (List.concatMap .plots model.islandMeshes) shore of
                Just plot ->
                    let
                        existing =
                            Dict.get plot.id model.builtPlots
                    in
                    ( model
                    , Task.perform ctor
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


{-| The controller's buttons for the room's connection banner while it asks
the player what to do: while the host is lost or this page takes the room
over, Start continues solo and Back leaves the room for the boats. Nothing
out of a room or while all is well.
-}
connectionPadAction : Gamepad.Edges -> SailModel -> Maybe SailMsg
connectionPadAction edges model =
    let
        asked =
            if edges.start then
                Just ContinueSolo

            else if edges.back then
                Just ReturnToShipyard

            else
                Nothing
    in
    case ( model.multiplayer, model.connection.state ) of
        ( Just _, Multiplayer.HostLost ) ->
            asked

        ( Just _, Multiplayer.Migrating ) ->
            asked

        _ ->
            Nothing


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
        let
            moveTrade delta =
                ( { m0 | tradeCursor = modBy 4 (m0.tradeCursor + delta) }, Cmd.none )

            selectedGood =
                Trading.allGoods |> List.drop (modBy 4 m0.tradeCursor) |> List.head
        in
        if Gamepad.navLeft edges then
            moveTrade -1

        else if Gamepad.navRight edges then
            moveTrade 1

        else if Gamepad.navUp edges then
            moveTrade -2

        else if Gamepad.navDown edges then
            moveTrade 2

        else if edges.x then
            case selectedGood of
                Just good ->
                    update (BuyGood good) m0

                Nothing ->
                    ( m0, Cmd.none )

        else if edges.y then
            case selectedGood of
                Just good ->
                    update (SellGood good) m0

                Nothing ->
                    ( m0, Cmd.none )

        else if edges.a then
            update ConfirmDefaultTrade m0

        else if edges.b then
            update CloseTrade m0

        else
            ( m0, Cmd.none )

    else if connectionPadAction edges m0 /= Nothing then
        -- The connection banner's buttons, sent back through `Main` (which
        -- leaves the room and fixes the page's hash).
        ( m0
        , connectionPadAction edges m0
            |> Maybe.map (\msg -> Task.perform (\() -> msg) (Task.succeed ()))
            |> Maybe.withDefault Cmd.none
        )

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
            stickVertical =
                abs padState.leftY >= abs padState.leftX

            sailMsgs =
                if edges.rb || edges.dpadUp || (edges.stickUp && stickVertical) then
                    [ RaiseSail ]

                else if edges.lb || edges.dpadDown || (edges.stickDown && stickVertical) then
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


handleGamepadInputP2 : Gamepad.State -> Gamepad.Edges -> SailModel -> ( SailModel, Cmd SailMsg )
handleGamepadInputP2 padState edges model =
    case model.player2 of
        Nothing ->
            ( model, Cmd.none )

        Just p2Raw ->
            let
                p2 =
                    { p2Raw | gamepad = padState }

                m0 =
                    { model | player2 = Just p2 }
            in
            if m0.graphics.lost then
                ( m0, Cmd.none )

            else if m0.showHelp then
                if edges.b || edges.start then
                    update ToggleHelp m0

                else
                    ( m0, Cmd.none )

            else if p2.tradeOpen then
                let
                    moveTrade delta =
                        ( { m0 | player2 = Just { p2 | tradeCursor = modBy 4 (p2.tradeCursor + delta) } }, Cmd.none )

                    selectedGood =
                        Trading.allGoods |> List.drop (modBy 4 p2.tradeCursor) |> List.head
                in
                if Gamepad.navLeft edges then
                    moveTrade -1

                else if Gamepad.navRight edges then
                    moveTrade 1

                else if Gamepad.navUp edges then
                    moveTrade -2

                else if Gamepad.navDown edges then
                    moveTrade 2

                else if edges.x then
                    case selectedGood of
                        Just good ->
                            update (P2BuyGood good) m0

                        Nothing ->
                            ( m0, Cmd.none )

                else if edges.y then
                    case selectedGood of
                        Just good ->
                            update (P2SellGood good) m0

                        Nothing ->
                            ( m0, Cmd.none )

                else if edges.a then
                    update P2ConfirmDefaultTrade m0

                else if edges.b then
                    update P2CloseTrade m0

                else
                    ( m0, Cmd.none )

            else if Hull.wrecked p2.hull then
                if edges.a || edges.start then
                    update RestartCourse m0

                else if edges.back then
                    update ToggleHelp m0

                else
                    ( m0, Cmd.none )

            else if isP2Ashore p2 then
                if edges.y || edges.b then
                    update P2ReturnToShip m0

                else if edges.a then
                    update P2BuildPlot m0

                else if edges.back || edges.start then
                    update ToggleHelp m0

                else
                    ( m0, Cmd.none )

            else
                let
                    stickVertical =
                        abs padState.leftY >= abs padState.leftX

                    sailMsgs =
                        if edges.rb || edges.dpadUp || (edges.stickUp && stickVertical) then
                            [ P2RaiseSail ]

                        else if edges.lb || edges.dpadDown || (edges.stickDown && stickVertical) then
                            [ P2LowerSail ]

                        else
                            []

                    fireMsgs =
                        if edges.rt || edges.x then
                            [ P2FireCannons ]

                        else
                            []

                    primaryMsgs =
                        if edges.b then
                            [ P2DropAnchor ]

                        else if edges.y then
                            [ P2LandParty ]

                        else if edges.a then
                            if intactHarbourAtState m0 p2.anchored p2.state /= Nothing then
                                [ P2OpenTrade ]

                            else if p2.anchored && LandParty.canLand (p2LandingFacts m0 p2) then
                                [ P2LandParty ]

                            else
                                [ P2DropAnchor ]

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


fireP2Cannons : List ( Muzzle, Float ) -> Bool -> SailModel -> PlayerTwo -> ( SailModel, Cmd SailMsg )
fireP2Cannons candidates _ model p2 =
    if p2.cannonCooldown > 0 || Hull.wrecked p2.hull then
        ( model, Cmd.none )

    else
        let
            targets =
                cannonTargetsFor 2 p2.state.position model

            foe =
                CannonPick.nearestFoe p2.state targets
        in
        if List.isEmpty p2.cannons then
            let
                aimDir =
                    case Physics.findBroadsideTarget p2.state targets of
                        Just ( _, aim, _ ) ->
                            let
                                p =
                                    Vec3.toRecord aim

                                s =
                                    Vec3.toRecord p2.state.position
                            in
                            vec3 (p.x - s.x) 0 (p.z - s.z)

                        Nothing ->
                            let
                                rad =
                                    degrees p2.state.heading
                            in
                            vec3 (cos rad) 0 (0 - sin rad)

                ( balls, _, targetHeading ) =
                    Physics.fireTowardsFrom p2.cannons 2 p2.state aimDir targets model.nextCannonId

                aimRec =
                    Vec3.toRecord aimDir

                shotBearing =
                    balls
                        |> List.head
                        |> Maybe.map (Physics.shotBearing p2.state)
                        |> Maybe.withDefault (atan2 aimRec.x aimRec.z * 180.0 / pi)
            in
            ( { model
                | cannonballs = model.cannonballs ++ balls
                , nextCannonId = model.nextCannonId + List.length balls
                , player2 =
                    Just
                        { p2
                            | cannonCooldown = cannonReload
                            , follow = CameraRig.setShootFocus shotBearing 1.8 p2.follow
                            , combatTurnTarget = Just targetHeading
                        }
              }
            , sfx Sound.CannonFire
            )

        else
            case CannonPick.selectCannon p2.state foe candidates of
                Just muzzle ->
                    let
                        ( balls, _, _ ) =
                            Physics.fireCannonAt muzzle foe 2 p2.state model.nextCannonId

                        aimDir =
                            Vec3.sub (Physics.cannonShotVelocity p2.state muzzle foe) (Physics.shipVelocity p2.state)

                        aimRec =
                            Vec3.toRecord aimDir

                        shotBearing =
                            balls
                                |> List.head
                                |> Maybe.map (Physics.shotBearing p2.state)
                                |> Maybe.withDefault (atan2 aimRec.x aimRec.z * 180.0 / pi)
                    in
                    ( { model
                        | cannonballs = model.cannonballs ++ balls
                        , nextCannonId = model.nextCannonId + List.length balls
                        , player2 =
                            Just
                                { p2
                                    | cannonCooldown = cannonReload
                                    , follow = CameraRig.setCannonShotFocus shotBearing 1.8 p2.follow
                                }
                      }
                    , sfx Sound.CannonFire
                    )

                Nothing ->
                    ( model, Cmd.none )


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
    walkPartyFor dt
        model
        model.landParty
        (steerInput model)
        (model.keyWalkForward || model.touchWalk || Gamepad.walkForward model.gamepad)
        (model.keyWalkBack || Gamepad.walkBackward model.gamepad)


walkPartyFor : Float -> SailModel -> Party -> Float -> Bool -> Bool -> Party
walkPartyFor dt model party turn forward back =
    case party of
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
                            { forward = forward
                            , back = back
                            , turn = turn
                            }
                            g
                            shore
                        )

                Nothing ->
                    party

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

        standingPiers =
            Harbours.intactFrom model.harbourDamage model.harbourFootprints

        standingTownPiers =
            Structures.standingTownPiers model.structures

        solidDecor =
            Physics.solidDecorOf model.course

        stepMotion boat st anchored sailLvl steer isRacing othersList =
            let
                sailed =
                    if anchored then
                        let
                            pos =
                                Vec3.toRecord st.position
                        in
                        { st
                            | speed = 0
                            , position = vec3 pos.x (Physics.seaElevation conditions.sea pos.x pos.z time) pos.z
                            , sail = Tuple.second (Physics.sailLevel sailLvl)
                        }

                    else
                        Physics.stepBoat
                            { dt = dt
                            , time = time
                            , steer = steer
                            , throttle =
                                if isRacing && not anchored then
                                    1

                                else
                                    0
                            , sea = conditions.sea
                            , sail = Tuple.second (Physics.sailLevel sailLvl)
                            }
                            conditions.wind
                            boat
                            model.course.islands
                            st

                drifted =
                    if isRacing && not anchored then
                        Physics.driftWith dt (Physics.courseCurrent (Physics.courseRoute model.course) sailed.position) sailed

                    else
                        sailed

                bumped =
                    Physics.bumpShips othersList drifted
                        |> Physics.keepInArena dt (Physics.sailingArena model.course.arena model.course.islands)

                ( afterHarbourPiers, rammedHarbs ) =
                    if anchored then
                        ( bumped, [] )

                    else
                        Harbours.collide standingPiers bumped

                ( afterTownPiers, rammedTowns ) =
                    if anchored then
                        ( afterHarbourPiers, [] )

                    else
                        Harbours.collide standingTownPiers afterHarbourPiers

                bumpedDrifted =
                    if anchored then
                        afterTownPiers

                    else
                        Physics.collideDecor solidDecor afterTownPiers

                reefImp =
                    Physics.checkReefGrounding (Physics.reefsOf model.course) boat st bumpedDrifted

                decorImp =
                    Physics.decorImpact solidDecor st bumpedDrifted

                finalSt =
                    case reefImp of
                        Just _ ->
                            { bumpedDrifted | bumped = True, speed = bumpedDrifted.speed * 0.6 }

                        Nothing ->
                            bumpedDrifted

                rockHit =
                    case Physics.rockImpact model.course.islands st finalSt of
                        Just s ->
                            Just s

                        Nothing ->
                            case decorImp of
                                Just s ->
                                    Just s

                                Nothing ->
                                    reefImp
            in
            { state = finalSt
            , bumpedShips = bumped
            , rammedHarbours = rammedHarbs
            , rammedTownPiers = rammedTowns
            , reefImpact = reefImp
            , rock = rockHit
            , roughSea = Physics.roughSeaStrain conditions.sea time boat finalSt
            }

        npcAndRemoteShips =
            List.map (\( p, ps ) -> { position = ps.position, radius = Pirates.collisionRadius p.kind }) (piratesNow ++ trafficNow { model | simTime = time })
                ++ (remotePlayers model |> List.map (\rp -> { position = rp.position, radius = shipBumpRadius }))
                ++ (if GhostShip.canTarget model.ghostShip then
                        [ { position = model.ghostShip.state.position, radius = shipBumpRadius } ]

                    else
                        []
                   )

        p1OtherShips =
            npcAndRemoteShips
                ++ (case model.player2 of
                        Just p2 ->
                            if not (Hull.wrecked p2.hull) then
                                [ { position = p2.state.position, radius = shipBumpRadius } ]

                            else
                                []

                        Nothing ->
                            []
                   )

        p1Motion =
            stepMotion model.boat model.state model.anchored nextSailLevel (steerInput model) racing p1OtherShips

        bumpedShips =
            p1Motion.bumpedShips

        rammedHarbours =
            p1Motion.rammedHarbours

        rammedTownPiers =
            p1Motion.rammedTownPiers

        reefImpact =
            p1Motion.reefImpact

        state =
            p1Motion.state

        rock =
            p1Motion.rock

        roughSea =
            p1Motion.roughSea

        p2WreckedBefore =
            model.player2 |> Maybe.map (.hull >> Hull.wrecked) |> Maybe.withDefault True

        p2Racing =
            not p2WreckedBefore

        p2MotionMaybe =
            model.player2
                |> Maybe.map
                    (\p2 ->
                        let
                            p2Others =
                                npcAndRemoteShips
                                    ++ (if racing then
                                            [ { position = state.position, radius = shipBumpRadius } ]

                                        else
                                            []
                                       )
                        in
                        stepMotion p2.boat p2.state p2.anchored p2.sailLevel (steerInputP2 p2) p2Racing p2Others
                    )

        rammedHarboursAll =
            rammedHarbours
                ++ (p2MotionMaybe |> Maybe.map .rammedHarbours |> Maybe.withDefault [])

        rammedTownPiersAll =
            rammedTownPiers
                ++ (p2MotionMaybe |> Maybe.map .rammedTownPiers |> Maybe.withDefault [])

        p2BoardingPirate =
            case ( model.player2, p2MotionMaybe ) of
                ( Just p2, Just pm ) ->
                    if p2Racing && model.pirateCooldown <= 0 then
                        piratesNow
                            |> List.filter (\( p, ps ) -> horizontal pm.state.position ps.position <= Pirates.boardingRange p.kind)
                            |> List.map Tuple.first
                            |> List.head

                    else
                        Nothing

                _ ->
                    Nothing

        clampUnsinkable h =
            if model.unsinkableHull && h.health < 10.0 then
                { h | health = 10.0 }

            else
                h

        p2Hull =
            case ( model.player2, p2MotionMaybe ) of
                ( Just p2, Just pm ) ->
                    Hull.step dt
                        p2Racing
                        { rock = pm.rock
                        , cannonHits =
                            (if p2BoardingPirate /= Nothing then
                                1

                             else
                                0
                            )
                                + p2HitCount
                        , roughSea = pm.roughSea
                        }
                        p2.hull
                        |> clampUnsinkable

                _ ->
                    Hull.fresh

        p2JustWrecked =
            model.player2 /= Nothing && Hull.wrecked p2Hull && not p2WreckedBefore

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
                |> clampUnsinkable

        justWrecked =
            Hull.wrecked hull && not wreckedBefore

        knocked =
            hull.health < model.hull.health - 3

        steppedDebris =
            let
                baseDebris =
                    if justWrecked then
                        Wreck.breakUp (Wreck.Ship { name = model.boat.name, scale = 1 }) state

                    else
                        Wreck.step dt conditions.sea time model.debris
            in
            case ( model.player2, p2MotionMaybe ) of
                ( Just p2, Just pm ) ->
                    if p2JustWrecked then
                        baseDebris ++ Wreck.breakUp (Wreck.Ship { name = p2.boat.name, scale = 1 }) pm.state

                    else
                        baseDebris

                _ ->
                    baseDebris

        -- Floating debris the boat sails through is fished out and patches
        -- the hull (`Sails.Wreck.salvage`), only while racing, as damage
        -- counts only while racing, and only while the hull is hurt and
        -- afloat (otherwise the pieces float on until they expire).
        ( debrisCollected, repairedHull, debrisAfterP1 ) =
            if racing then
                Wreck.salvage state.position hull steppedDebris

            else
                ( 0, hull, steppedDebris )

        ( p2RepairedHull, debris ) =
            case ( model.player2, p2MotionMaybe ) of
                ( Just _, Just pm ) ->
                    if p2Racing then
                        let
                            ( _, h2, d2 ) =
                                Wreck.salvage pm.state.position p2Hull debrisAfterP1
                        in
                        ( h2, d2 )

                    else
                        ( p2Hull, debrisAfterP1 )

                _ ->
                    ( p2Hull, debrisAfterP1 )

        ( progressAfterHarbours, passed ) =
            if racing || p2Racing then
                let
                    openHarbours =
                        intactWaypoints model

                    ( p, passedWp ) =
                        if racing then
                            Physics.stepProgress dt state openHarbours model.progress

                        else
                            ( model.progress, Nothing )
                in
                if racing && Physics.canDropAnchor openHarbours model.progress state then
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

        p1Slot =
            mySlot model

        -- Partition balls per shooter so P1 and P2 (and online rivals) can hit
        -- each other when pvpShooting is enabled without self-hitting; when
        -- pvpShooting is disabled, player-fired balls (< 100) ignore player
        -- boats while NPC balls (>= 100) still hit players.
        skipForP1 b =
            if model.pvpShooting then
                b.sourceSlot == p1Slot

            else
                b.sourceSlot < 100

        ( p1Balls, notP1Balls ) =
            List.partition skipForP1 flying

        ( notP1AfterP1, boatFlashes1, boatHitCount ) =
            if racing then
                Physics.checkBoatHits state.position notP1Balls

            else
                ( notP1Balls, [], 0 )

        afterP1Hits =
            p1Balls ++ notP1AfterP1

        skipForP2 b =
            if model.pvpShooting then
                b.sourceSlot == 2

            else
                b.sourceSlot < 100

        ( p2Balls, notP2Balls ) =
            if model.player2 /= Nothing then
                List.partition skipForP2 afterP1Hits

            else
                ( [], afterP1Hits )

        ( notP2AfterP2, boatFlashes2, p2HitCount ) =
            case p2MotionMaybe of
                Just pm ->
                    if p2Racing then
                        Physics.checkBoatHits pm.state.position notP2Balls

                    else
                        ( notP2Balls, [], 0 )

                Nothing ->
                    ( notP2Balls, [], 0 )

        afterBoatHitsRaw =
            p2Balls ++ notP2AfterP2

        isFriendlyBall b =
            b.sourceSlot == p1Slot || (model.player2 /= Nothing && b.sourceSlot == 2)

        ( ownFlying, afterBoatHits ) =
            List.partition isFriendlyBall afterBoatHitsRaw

        boatFlashes =
            boatFlashes1 ++ boatFlashes2

        activePlayerPositions =
            (if racing then
                [ state.position ]

             else
                []
            )
                ++ (case p2MotionMaybe of
                        Just pm ->
                            if p2Racing then
                                [ pm.state.position ]

                            else
                                []

                        Nothing ->
                            []
                   )

        ( pirateShots, nextShotId, pirateGuns ) =
            if not (List.isEmpty activePlayerPositions) then
                pirateVolleys dt activePlayerPositions model.structures model.nextCannonId piratesNow model.pirateGuns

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
            if model.pvpShooting then
                remotePlayers model
                    |> List.map (\rp -> { slot = rp.slot, position = rp.position, radius = shipHitRadius })

            else
                []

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
            Harbours.checkHits (List.filter (\( i, _ ) -> not (List.member i rammedHarboursAll)) standingPiers) afterShipHits

        ( harbourDamage, shotDownHarbours ) =
            Harbours.recordHits harbourHits (List.foldl Harbours.wreck model.harbourDamage rammedHarboursAll)

        rammedHeading =
            if not (List.isEmpty rammedHarbours) then
                bumpedShips.heading

            else
                p2MotionMaybe |> Maybe.map (.bumpedShips >> .heading) |> Maybe.withDefault bumpedShips.heading

        rammedSpeed =
            if not (List.isEmpty rammedHarbours) then
                bumpedShips.speed

            else
                p2MotionMaybe |> Maybe.map (.bumpedShips >> .speed) |> Maybe.withDefault bumpedShips.speed

        pierDebris =
            List.concatMap
                (\( i, fp ) ->
                    if List.member i rammedHarboursAll then
                        Harbours.ram fp rammedHeading rammedSpeed

                    else if List.member i shotDownHarbours then
                        Harbours.smash fp 0 0

                    else
                        []
                )
                standingPiers

        smashedHarbours =
            rammedHarboursAll ++ shotDownHarbours

        -- Balls hitting the buildings and town piers still standing
        -- (`Sails.Structures`): the boat's own balls hit both, the patrol
        -- ships' balls only buildings. At its durability one falls.
        standingStructures =
            Structures.standing model.structures
                |> List.filter (\s -> not (List.member s.id rammedTownPiersAll))

        ( afterStructures, structureFlashes, ownStructureHits ) =
            Structures.checkHits standingStructures afterPirates

        ( othersAfterStructures, otherStructureFlashes, otherStructureHits ) =
            Structures.checkHits (List.filter (.kind >> Structures.isBuilding) standingStructures) afterBoatHits

        rammedTownPierHits =
            List.concatMap (List.repeat (Structures.durability Structures.TownPier)) rammedTownPiersAll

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
                    , p2Position = Maybe.map (.state >> .position) p2MotionMaybe
                    , p2Hit = p2HitCount > 0
                    , p2Hull = p2RepairedHull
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
                , toast = Maybe.map (\f -> ( Toast.StandardDropped f, 1.8 )) model.state.carriedStandard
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
                                , toast = Just ( Toast.StandardSeized f, 2.0 )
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
                                        , toast = Just ( Toast.StandardSeized enemyFaction, 2.0 )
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
                            , toast = Just ( Toast.StandardRepatriated carriedEnemy, 2.5 )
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

        treasure1 =
            if racing then
                Physics.reachedTreasure state model.course.treasures progressAfterHarbours.treasureFound

            else
                []

        treasure2 =
            case p2MotionMaybe of
                Just pm ->
                    if p2Racing then
                        Physics.reachedTreasure pm.state model.course.treasures (progressAfterHarbours.treasureFound ++ List.map .id treasure1)

                    else
                        []

                Nothing ->
                    []

        treasure =
            treasure1 ++ treasure2

        -- The coins of this frame (`Sails.Coins`); the harbour's coins
        -- are already in `progressAfterHarbours`.
        sunkCoins =
            Coins.pirateSunk * List.length sunkNow

        boardingCoins =
            if boarding || p2BoardingPirate /= Nothing then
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
        ( landScored1, landDug1 ) =
            if racing then
                LandParty.collectLandTreasure walked model.landTreasures seaScored

            else
                ( seaScored, [] )

        ( landScored, landDug2 ) =
            if p2Racing then
                LandParty.collectLandTreasure p2Walked model.landTreasures landScored1

            else
                ( landScored1, [] )

        landDug =
            landDug1 ++ landDug2

        -- Caught by the pirate band: they take `Coins.pirateBoarded` of
        -- the coins, never below 0; treasure already dug up stays.
        progress =
            let
                penaltyCount =
                    (if caught then
                        1

                     else
                        0
                    )
                        + (if p2Caught then
                            1

                           else
                            0
                          )
            in
            if penaltyCount > 0 then
                { landScored | coins = max 0 (landScored.coins - penaltyCount * Coins.pirateBoarded) }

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
                ++ (if boardingCoins + List.length treasure1 * Coins.treasureChest > 0 then
                        Coins.pop coinSeed (Physics.shipVelocity state) state.position

                    else
                        []
                   )
                ++ (case p2MotionMaybe of
                        Just pm ->
                            if not (List.isEmpty treasure2) || p2BoardingPirate /= Nothing then
                                Coins.pop (coinSeed + 17) (Physics.shipVelocity pm.state) pm.state.position

                            else
                                []

                        Nothing ->
                            []
                   )
                ++ List.concatMap (\t -> Coins.pop (coinSeed + t.id) (vec3 0 0 0) t.position) landDug

        treasureToast =
            if List.isEmpty treasure && List.isEmpty landDug then
                Nothing

            else
                Just ( Toast.TreasureFound (treasureCoins + landCoins), 1.6 )

        passToast =
            case passed of
                Just _ ->
                    Just ( Toast.HarbourDocked (List.length progress.harboursVisited) (List.length model.course.waypoints) Coins.harbourDocked, 1.0 )

                Nothing ->
                    Nothing

        harbourToast =
            if not (List.isEmpty smashedHarbours) then
                Just ( Toast.HarbourSmashed, 1.8 )

            else
                Nothing

        hitToast =
            if countedHits > 0 then
                Just ( Toast.CannonHit, 1.0 )

            else
                Nothing

        hullToast =
            if justWrecked then
                Just ( Toast.Shipwrecked, 2.0 )

            else
                case boardingPirate of
                    Just pirate ->
                        Just ( Toast.FactionBoarding pirate.faction boardingCoins, 1.4 )

                    Nothing ->
                        case ( sunkNow, trafficSunkNow ) of
                            ( ( sunkPirate, _ ) :: _, _ ) ->
                                Just ( Toast.FactionSunk sunkPirate.faction sunkCoins, 1.4 )

                            ( [], _ :: _ ) ->
                                Just ( Toast.PeacefulSunk Coins.peacefulSunk, 1.6 )

                            ( [], [] ) ->
                                if knocked then
                                    Just ( Toast.HullDamaged (Hull.percent repairedHull), 1.2 )

                                else
                                    Nothing

        reefToast =
            case reefImpact of
                Just _ ->
                    Just ( Toast.ReefScrape, 1.8 )

                Nothing ->
                    Nothing

        ghostToast =
            if ghostBanished then
                Just ( Toast.GhostShipBanished, 2.5 )

            else if ghostAppeared then
                Just ( Toast.GhostShipAppeared, 2.0 )

            else
                Nothing

        -- The pirate band coming ashore, by the faction of its ship, and
        -- the party caught.
        bandToast =
            case bandLanding of
                Just l ->
                    Just ( Toast.BandLanded l.faction, 2.2 )

                Nothing ->
                    if caught then
                        Just ( Toast.PartyCaught caughtCoins, 2.2 )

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
        nearBoat p =
            withinEarshot state.position p
                || (p2MotionMaybe
                        |> Maybe.map (\pm -> withinEarshot pm.state.position p)
                        |> Maybe.withDefault False
                   )

        ownBallIds =
            model.cannonballs
                |> List.filter isFriendlyBall
                |> List.map .id

        p2Knocked =
            case model.player2 of
                Just p2 ->
                    p2Hull.health < p2.hull.health - 3

                Nothing ->
                    False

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
            , if justWrecked || p2JustWrecked then
                sfx Sound.Shipwrecked

              else if knocked then
                sfx (Sound.HullHit (clamp 0.4 1 ((model.hull.health - hull.health) / 20)))

              else if p2Knocked then
                sfx
                    (Sound.HullHit
                        (clamp 0.4
                            1
                            (((model.player2 |> Maybe.map (.hull >> .health) |> Maybe.withDefault p2Hull.health) - p2Hull.health) / 20)
                        )
                    )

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

        fullAspect =
            toFloat (max 1 model.viewportWidth) / toFloat (max 1 model.viewportHeight)

        aspect =
            if model.player2 /= Nothing then
                if model.viewportWidth >= model.viewportHeight then
                    (toFloat (max 1 model.viewportWidth) * 0.5) / toFloat (max 1 model.viewportHeight)

                else
                    toFloat (max 1 model.viewportWidth) / (toFloat (max 1 model.viewportHeight) * 0.5)

            else
                fullAspect

        -- A hard knock on rock jolts the camera by how hard it was; the
        -- boat breaking up jolts it fully. Nudges do not.
        shake =
            (if racing then
                Maybe.withDefault 0 (Maybe.map CameraRig.knockShake rock)

             else
                0
            )
                + (if boatHitCount > 0 then
                    0.45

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

        stepLandAndBand isNowRacing curWrecked walkingParty existingBand =
            let
                w =
                    if curWrecked then
                        Aboard

                    else
                        walkingParty

                ( stepped, landing, gotCaught ) =
                    case ( w, existingBand ) of
                        ( Ashore shore, Just b ) ->
                            case ( isNowRacing, List.head (List.drop shore.island model.course.islands) ) of
                                ( True, Just isl ) ->
                                    let
                                        s =
                                            LandParty.pirateStep dt isl shore b

                                        lnd =
                                            if not (LandParty.bandDue shore s) then
                                                Nothing

                                            else if List.isEmpty model.pirates then
                                                Nothing

                                            else
                                                LandParty.pirateLanding model.playerFaction
                                                    isl
                                                    shore.position
                                                    (List.map (\( p, ps ) -> ( p.faction, ps.position )) piratesNow)
                                    in
                                    case lnd of
                                        Just l ->
                                            ( Just (LandParty.landBand isl shore.position l s), lnd, False )

                                        Nothing ->
                                            ( Just s, Nothing, LandParty.captured shore s )

                                _ ->
                                    ( Just b, Nothing, False )

                        _ ->
                            ( existingBand, Nothing, False )

                finalParty =
                    if gotCaught then
                        Aboard

                    else
                        w

                finalBand =
                    if finalParty == Aboard then
                        Nothing

                    else
                        stepped
            in
            { walked = w, landing = landing, caught = gotCaught, landParty = finalParty, band = finalBand }

        p1Land =
            stepLandAndBand racing (Hull.wrecked hull) (walkParty dt model) model.band

        walked =
            p1Land.walked

        bandLanding =
            p1Land.landing

        caught =
            p1Land.caught

        landParty =
            p1Land.landParty

        band =
            p1Land.band

        p2WalkedInput =
            case model.player2 of
                Just p2 ->
                    walkPartyFor dt
                        model
                        p2.landParty
                        (steerInputP2 p2)
                        (p2.keyWalkForward || p2.touchWalk || Gamepad.walkForward p2.gamepad)
                        (p2.keyWalkBack || Gamepad.walkBackward p2.gamepad)

                Nothing ->
                    Aboard

        p2Land =
            case model.player2 of
                Just p2 ->
                    stepLandAndBand p2Racing (Hull.wrecked p2Hull) p2WalkedInput p2.band

                Nothing ->
                    { walked = Aboard, landing = Nothing, caught = False, landParty = Aboard, band = Nothing }

        p2Walked =
            p2Land.walked

        p2Caught =
            p2Land.caught

        -- Back on board this frame: the HUD hides the steering and Walk
        -- buttons at anchor, so their pointer-up never comes.
        boarded =
            isAshore model && landParty == Aboard

        p1FramingHint =
            if model.fourthFraming then
                framingInterestFor model landParty band state

            else
                Nothing

        -- Ashore, the camera follows the party instead of the ship.
        follow =
            (case landParty of
                Ashore shore ->
                    CameraRig.stepFollowWithHint dt aspect shore.position shore.heading shore.speed Nothing p1FramingHint model.follow

                Aboard ->
                    CameraRig.stepFollowWithHint dt aspect state.position state.heading state.speed Nothing p1FramingHint model.follow
            )
                |> CameraRig.jolt shake

        anyBoatActive =
            not (Hull.wrecked hull) || (model.player2 /= Nothing && not (Hull.wrecked p2RepairedHull))

        audioCmd =
            if model.audioMuted then
                Cmd.none

            else
                Ports.updateAudioState
                    { active = anyBoatActive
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

        ( p1FocusPos, p1FocusHeading ) =
            case landParty of
                Ashore shore ->
                    ( shore.position, shore.heading )

                Aboard ->
                    ( state.position, state.heading )

        ( p2FocusPos, p2FocusHeading ) =
            case ( p2Land.landParty, p2MotionMaybe ) of
                ( Ashore shore, _ ) ->
                    ( shore.position, shore.heading )

                ( Aboard, Just pm ) ->
                    ( pm.state.position, pm.state.heading )

                _ ->
                    ( state.position, state.heading )

        p2ShakeVal =
            case ( model.player2, p2MotionMaybe ) of
                ( Just _, Just pm ) ->
                    (if p2Racing then
                        Maybe.withDefault 0 (Maybe.map CameraRig.knockShake pm.rock)

                     else
                        0
                    )
                        + (if p2HitCount > 0 then
                            0.45

                           else
                            0
                          )
                        + (if p2JustWrecked then
                            1

                           else if not (List.isEmpty pm.rammedHarbours) then
                            0.6

                           else
                            0
                          )

                _ ->
                    0

        hotSeatForceSplit =
            case model.player2 of
                Just p2 ->
                    not model.dynamicSplit
                        || model.p1Building
                        || model.p2Building
                        || model.tradeOpen
                        || p2.tradeOpen
                        || model.showHelp
                        || (Hull.wrecked repairedHull /= Hull.wrecked p2RepairedHull)

                Nothing ->
                    True

        hotSeatMergedNext =
            case model.player2 of
                Just _ ->
                    nextHotSeatMerged
                        { currentlyMerged = model.hotSeatMerged
                        , forceSplit = hotSeatForceSplit
                        , separation = horizontal p1FocusPos p2FocusPos
                        }

                Nothing ->
                    False

        nextSharedFollow =
            if model.player2 /= Nothing then
                CameraRig.stepSharedFollow dt fullAspect p1FocusPos p1FocusHeading p2FocusPos p2FocusHeading model.sharedFollow
                    |> CameraRig.jolt (max shake p2ShakeVal)

            else
                follow
    in
    ( { model
        | state = state
        , progress = progress
        , follow = follow
        , sharedFollow = nextSharedFollow
        , hotSeatMerged = hotSeatMergedNext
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
            if boarding || p2BoardingPirate /= Nothing then
                Pirates.boardingCooldown

            else
                max 0 (model.pirateCooldown - dt)
        , cannonCooldown = newCooldown
        , player2 =
            case ( model.player2, p2MotionMaybe ) of
                ( Just p2, Just pm ) ->
                    let
                        p2Boarded =
                            isP2Ashore p2 && p2Land.landParty == Aboard

                        p2Shake =
                            p2ShakeVal

                        p2FramingHint =
                            if model.fourthFraming then
                                framingInterestFor model p2Land.landParty p2Land.band pm.state

                            else
                                Nothing

                        p2Follow =
                            (case p2Land.landParty of
                                Ashore shore ->
                                    CameraRig.stepFollowWithHint dt aspect shore.position shore.heading shore.speed Nothing p2FramingHint p2.follow

                                Aboard ->
                                    CameraRig.stepFollowWithHint dt aspect pm.state.position pm.state.heading pm.state.speed Nothing p2FramingHint p2.follow
                            )
                                |> CameraRig.jolt p2Shake

                        p2NextToast =
                            if p2JustWrecked then
                                Just ( Toast.Shipwrecked, 2.0 )

                            else if p2Land.caught then
                                Just ( Toast.PartyCaught caughtCoins, 2.2 )

                            else
                                p2.toast
                                    |> Maybe.andThen
                                        (\( s, left ) ->
                                            if left - dt > 0 then
                                                Just ( s, left - dt )

                                            else
                                                Nothing
                                        )
                    in
                    Just
                        { p2
                            | state = pm.state
                            , follow = p2Follow
                            , hull = p2RepairedHull
                            , cannonCooldown = max 0 (p2.cannonCooldown - dt)
                            , rockTimer =
                                if p2Racing && pm.rock /= Nothing then
                                    rockWarningSeconds

                                else
                                    max 0 (p2.rockTimer - dt)
                            , seaStrain =
                                if p2Racing then
                                    pm.roughSea

                                else
                                    0
                            , landParty = p2Land.landParty
                            , band = p2Land.band
                            , keyWalkForward = p2.keyWalkForward && not p2Boarded
                            , keyWalkBack = p2.keyWalkBack && not p2Boarded
                            , touchLeft = p2.touchLeft && not p2Boarded
                            , touchRight = p2.touchRight && not p2Boarded
                            , touchWalk = p2.touchWalk && not p2Boarded
                            , toast = p2NextToast
                            , combatTurnTarget =
                                case p2.combatTurnTarget of
                                    Just targetH ->
                                        let
                                            rawErr =
                                                targetH - pm.state.heading

                                            err =
                                                rawErr - 360.0 * toFloat (floor ((rawErr + 180.0) / 360.0))
                                        in
                                        if abs err < 3.0 || p2.touchLeft || p2.touchRight || p2.keyLeft || p2.keyRight || abs (Gamepad.steer p2.gamepad) > 0.01 || p2.anchored then
                                            Nothing

                                        else
                                            Just targetH

                                    Nothing ->
                                        Nothing
                        }

                _ ->
                    model.player2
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
pirateVolleys : Float -> List Vec3 -> Structures.State -> Int -> List ( Pirate, SailingState ) -> Dict Int Float -> ( List Cannonball, Int, Dict Int Float )
pirateVolleys dt boatPositions structures nextId pirates guns =
    List.foldl
        (\( pirate, ps ) ( balls, id, reload ) ->
            let
                left =
                    (Dict.get pirate.id reload |> Maybe.withDefault 0) - dt

                nearestBoatPos =
                    boatPositions
                        |> List.sortBy (\bp -> horizontal ps.position bp)
                        |> List.head
                        |> Maybe.withDefault (vec3 9999 0 9999)

                target =
                    if left <= 0 then
                        Structures.npcTarget Pirates.reach
                            ps.position
                            nearestBoatPos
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
    Decode.map3 (\code key tagName -> ( code, key, tagName ))
        (Decode.field "code" Decode.string)
        (Decode.oneOf [ Decode.field "key" Decode.string, Decode.succeed "" ])
        (Decode.oneOf [ Decode.at [ "target", "tagName" ] Decode.string, Decode.succeed "" ])
        |> Decode.andThen
            (\( code, key, tagName ) ->
                let
                    interactive =
                        List.member (String.toUpper tagName) [ "BUTTON", "A", "INPUT", "TEXTAREA", "SELECT" ]
                in
                if interactive && (code == "Enter" || code == "Space") then
                    Decode.fail "interactive target"

                else if key == "?" then
                    Decode.succeed (KeyDown "QuestionMark")

                else
                    Decode.succeed (KeyDown code)
            )


subscriptions : SailModel -> Sub SailMsg
subscriptions model =
    Sub.batch
        [ Browser.Events.onAnimationFrameDelta Tick
        , -- The banner's countdown to a lost host's deadline, only in a room;
          -- a quarter second so its m:ss never skips a second.
          if model.multiplayer /= Nothing && model.connection.deadlineMs /= Nothing then
            Time.every 250 (Time.posixToMillis >> toFloat >> ConnectionClock)

          else
            Sub.none
        , Browser.Events.onKeyDown keyDownDecoder
        , Browser.Events.onKeyUp (Decode.map KeyUp (Decode.field "code" Decode.string))
        , Browser.Events.onVisibilityChange VisibilityChanged
        , Ports.windowBlurred (\() -> WindowBlurred)
        , GamePorts.tiltSteer TiltSteer
        , GamePorts.tiltOrientationReceived TiltOrientation
        ]



-- VIEW


{-| Geometry of another player's ship by vehicle id (see `Main`), and whether
it is still on its way.
-}
type alias RemoteShipLookup =
    String -> { mesh : Maybe ShipMesh, loading : Bool }


{-| Another player's boat in its natural brick and sail colours: the ship they
shared (a built-in boat or their own build), or the default boat until it arrives.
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
    , sailTint = Nothing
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
    viewRaceWithBuilders model
        callbacks
        model.multiplayer
        { p1Builder = Nothing, p2Builder = Nothing, mapSail = identity }


{-| Build the live archipelago `Render.WorldScene` (excluding the active plot's
cached marker/structure) so `Pages.Build` in `PlotMode` can render the real
island, ocean, sky, crew, and ships right behind the editable bricks.
-}
worldSceneForPlotBuilder :
    SailModel
    ->
        { meshFor : String -> Maybe ShipMesh
        , remoteShip : RemoteShipLookup
        , props : Render.Props
        }
    -> String
    -> Maybe ( IslandDressing.PlotPlan, Render.WorldScene )
worldSceneForPlotBuilder model callbacks activePlotId =
    let
        maybePlot =
            model.islandMeshes
                |> List.concatMap .plots
                |> List.filter (\p -> p.id == activePlotId)
                |> List.head
    in
    maybePlot
        |> Maybe.map
            (\plot ->
                let
                    wrecked =
                        Hull.wrecked model.hull

                    ownBoat =
                        if wrecked then
                            []

                        else
                            [ { mesh = callbacks.meshFor model.boat.name, state = model.state, sailTint = Nothing, isGhost = False, anchored = model.anchored, scale = 1 } ]

                    p2Boat =
                        case model.player2 of
                            Just p2 ->
                                if Hull.wrecked p2.hull then
                                    []

                                else
                                    [ { mesh = callbacks.meshFor p2.boat.name, state = p2.state, sailTint = Nothing, isGhost = False, anchored = p2.anchored, scale = 1 } ]

                            Nothing ->
                                []

                    ghostBoat =
                        if model.ghostShip.active then
                            [ Render.ghostBoat (callbacks.meshFor NpcShips.frigateName) model.ghostShip.state ]

                        else
                            []

                    boats =
                        ownBoat
                            ++ p2Boat
                            ++ List.map (remoteBoat model.standards callbacks.remoteShip) (remotePlayers model)
                            ++ List.map (pirateBoat model.standards callbacks.meshFor) (afloatPirates model)
                            ++ List.map (peacefulBoat callbacks.meshFor) (trafficNow model)
                            ++ ghostBoat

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

                    filteredIslands =
                        List.indexedMap
                            (\i entry ->
                                if i == plot.island then
                                    IslandMesh.excludePlot activePlotId entry

                                else
                                    entry
                            )
                            model.islandMeshes

                    p2Crews =
                        case model.player2 of
                            Just p2 ->
                                case p2.landParty of
                                    Ashore shore ->
                                        [ shore ]

                                    Aboard ->
                                        []

                            Nothing ->
                                []
                in
                ( plot
                , { course = model.course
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
                  , islandMeshes = filteredIslands
                  , debris = model.debris
                  , coins = model.flyingCoins
                  , shipMeshOf = shipMeshOf
                  , standards = model.standards
                  , harbourDamage = model.harbourDamage
                  , structures = model.structures
                  , damageMarks = model.damageMarks
                  , landParty = model.landParty
                  , remoteCrews = p2Crews
                  , band = model.band
                  , quality = model.quality
                  , renderScale = toFloat (FrameGuard.scaled model.frameGuard 1000) / 1000
                  }
                )
            )


{-| Draw the race with optional independent split-screen plot builders embedded
in Player 1 and/or Player 2's screen half while the other player keeps sailing.
-}
viewSailWithBuilders :
    SailModel
    ->
        { onReturnToShipyard : SailMsg
        , onRestartCourse : SailMsg
        , onNewMap : SailMsg
        , meshFor : String -> Maybe ShipMesh
        , remoteShip : RemoteShipLookup
        , props : Render.Props
        }
    -> { p1Builder : Maybe (Html msg), p2Builder : Maybe (Html msg), mapSail : SailMsg -> msg }
    -> Html msg
viewSailWithBuilders model callbacks builders =
    viewRaceWithBuilders model callbacks model.multiplayer builders


viewRaceWithBuilders :
    SailModel
    -> { onReturnToShipyard : SailMsg, onRestartCourse : SailMsg, onNewMap : SailMsg, meshFor : String -> Maybe ShipMesh, remoteShip : RemoteShipLookup, props : Render.Props }
    -> Maybe RoomState
    -> { p1Builder : Maybe (Html msg), p2Builder : Maybe (Html msg), mapSail : SailMsg -> msg }
    -> Html msg
viewRaceWithBuilders model callbacks maybeRoom builders =
    let
        wrecked =
            Hull.wrecked model.hull

        -- A wrecked boat is drawn as its loose bricks (`debris`) instead.
        ownBoat =
            if wrecked then
                []

            else
                [ { mesh = callbacks.meshFor model.boat.name, state = model.state, sailTint = Nothing, isGhost = False, anchored = model.anchored, scale = 1 } ]

        p2Boat =
            case model.player2 of
                Just p2 ->
                    if Hull.wrecked p2.hull then
                        []

                    else
                        [ ( 2, { mesh = callbacks.meshFor p2.boat.name, state = p2.state, sailTint = Nothing, isGhost = False, anchored = p2.anchored, scale = 1 } ) ]

                Nothing ->
                    []

        ghostBoat =
            if model.ghostShip.active then
                [ Render.ghostBoat (callbacks.meshFor NpcShips.frigateName) model.ghostShip.state ]

            else
                []

        -- The boats of the scene by slot, for the ships' durability bars
        -- to follow (`shipMarksFollow`).
        slottedBoats =
            List.map (\b -> ( mySlot model, b )) ownBoat
                ++ p2Boat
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

        p1Actions =
            let
                nearbyPlot =
                    case model.landParty of
                        Ashore shore ->
                            LandParty.nearbyPlot (List.concatMap .plots model.islandMeshes) shore

                        Aboard ->
                            Nothing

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
            { nearbyPlot = nearbyPlot
            , hudActions =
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

        renderPlayerHalf cfg =
            let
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
                    , damageMarks = shipMarksFollow (CameraRig.followView cfg.follow) slottedBoats model.damageMarks
                    , landParty = cfg.landParty
                    , remoteCrews = cfg.remoteCrews
                    , band = cfg.band
                    , quality = model.quality
                    , renderScale = toFloat (FrameGuard.scaled model.frameGuard 1000) / 1000
                    }

                harbourAtBoat =
                    intactHarbourAtState model cfg.anchored cfg.state

                tradeModal =
                    if cfg.tradeOpen then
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

                canBuildPlot =
                    cfg.nearbyPlot
                        |> Maybe.map
                            (\plot ->
                                { plotId = plot.id
                                , isBuilt = Dict.member plot.id model.builtPlots
                                }
                            )

                ashoreFlag =
                    case cfg.landParty of
                        Ashore _ ->
                            True

                        Aboard ->
                            False

                canLandFlag =
                    cfg.landParty == Aboard && LandParty.canLand { racing = not (Hull.wrecked cfg.hull), anchored = cfg.anchored, wrecked = Hull.wrecked cfg.hull, boat = cfg.state.position, island = LandParty.landingIsland model.course.islands cfg.state.position |> Maybe.map Tuple.second }

                badgeHtml =
                    case cfg.badge of
                        Just b ->
                            div
                                [ Attr.attribute "data-testid" b.testId
                                , Attr.class "absolute top-14 left-2 z-30 flex items-center gap-1.5 px-2.5 py-1 rounded-lg border bg-slate-950/80 shadow-lg pointer-events-none"
                                , Attr.style "border-color" b.color
                                ]
                                [ span [ Attr.class "w-2.5 h-2.5 rounded-full", Attr.style "background" b.color ] []
                                , span [ Attr.class "text-xs font-black text-white" ] [ text b.label ]
                                , XboxHints.smallHintOrIcon cfg.xboxConnected
                                    BtnLS
                                    (span [ Attr.class "text-xs font-mono text-slate-400" ] [ text ("[" ++ b.fallback ++ "]") ])
                                ]

                        Nothing ->
                            text ""
            in
            div [ Attr.class cfg.containerClass ]
                [ Keyed.node "div"
                    [ Attr.class "absolute inset-0 z-0"
                    , on "pointerdown"
                        (Decode.map3 (\x y pt -> cfg.pointerFire { x = x, y = y, pointerType = pt })
                            (Decode.field "clientX" Decode.float)
                            (Decode.field "clientY" Decode.float)
                            (Decode.at [ "pointerType" ] Decode.string)
                        )
                    ]
                    [ ( GraphicsLoss.canvasKey cfg.canvasKey model.graphics
                      , Render.renderWorld
                            (GraphicsLoss.canvasEvents { onLost = GraphicsLost, onRestored = GraphicsRestored })
                            (CameraRig.followView cfg.follow)
                            worldArgs
                            (FrameGuard.scaled model.frameGuard cfg.vpWidth)
                            (FrameGuard.scaled model.frameGuard cfg.vpHeight)
                      )
                    ]
                , badgeHtml
                , if Hull.wrecked cfg.hull then
                    HUD.viewWreckedWith cfg.xboxConnected model.language { onRestart = callbacks.onRestartCourse, onExit = callbacks.onReturnToShipyard }

                  else
                    HUD.viewHud
                        { progress = model.progress
                        , course = model.course
                        , state = cfg.state
                        , cameraYaw = cfg.follow.yaw
                        , cannonReady = cfg.cannonCooldown <= 0
                        , touchShoot = cfg.touchShoot
                        , audioMuted = model.audioMuted
                        , musicMuted = model.musicMuted
                        , tilt = cfg.tilt
                        , toast =
                            if graphicsGaveUp model.graphics then
                                Just Toast.GraphicsFailed

                            else if model.graphics.lost then
                                Just Toast.GraphicsRestoring

                            else
                                cfg.toast
                        , sailLevel = cfg.sailLevel
                        , wind = conditions.wind
                        , weather = Weather.label model.weather
                        , flash = conditions.flash
                        , hull = cfg.hull
                        , hazards = { rocks = cfg.rockTimer > 0, pounding = cfg.seaStrain > poundingStrain }
                        , language = model.language
                        , isMobile = isMobileViewport cfg.tilt cfg.vpWidth
                        , canAnchor = Physics.canDropAnchor (intactWaypoints model) model.progress cfg.state
                        , isAnchored = cfg.anchored
                        , canLand = canLandFlag
                        , ashore = ashoreFlag
                        , showHelp = cfg.showHelp
                        , room = cfg.room
                        , canTrade = harbourAtBoat /= Nothing
                        , tradeModal = tradeModal
                        , canBuildPlot = canBuildPlot
                        , xboxConnected = cfg.xboxConnected
                        , tradeCursor = cfg.tradeCursor
                        , actions = cfg.hudActions
                        }
                ]

        isWide =
            model.viewportWidth >= model.viewportHeight

        halfW =
            if isWide then
                max 1 (model.viewportWidth // 2)

            else
                model.viewportWidth

        halfH =
            if isWide then
                model.viewportHeight

            else
                max 1 (model.viewportHeight // 2)

        viewportNodes =
            case model.player2 of
                Nothing ->
                    [ renderPlayerHalf
                        { containerClass = "relative w-full h-full overflow-hidden"
                        , canvasKey = "world"
                        , pointerFire = PointerFire
                        , vpWidth = model.viewportWidth
                        , vpHeight = model.viewportHeight
                        , state = model.state
                        , follow = model.follow
                        , hull = model.hull
                        , sailLevel = model.sailLevel
                        , anchored = model.anchored
                        , landParty = model.landParty
                        , remoteCrews =
                            if model.multiplayer == Nothing then
                                []

                            else
                                Dict.values model.remoteCrews
                        , band = model.band
                        , cannonCooldown = model.cannonCooldown
                        , touchShoot = model.touchShoot
                        , tilt = model.tilt
                        , toast = Maybe.map Tuple.first model.toast
                        , rockTimer = model.rockTimer
                        , seaStrain = model.seaStrain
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
                        , tradeOpen = model.tradeOpen
                        , tradeCursor = model.tradeCursor
                        , xboxConnected = model.gamepad.connected
                        , nearbyPlot = p1Actions.nearbyPlot
                        , hudActions = p1Actions.hudActions
                        , badge = Nothing
                        }
                        |> Html.map builders.mapSail
                    ]

                Just p2 ->
                    let
                        p2NearbyPlot =
                            case p2.landParty of
                                Ashore shore ->
                                    LandParty.nearbyPlot (List.concatMap .plots model.islandMeshes) shore

                                Aboard ->
                                    Nothing

                        p2OnBuildPlotMsg =
                            case p2NearbyPlot of
                                Just plot ->
                                    let
                                        existing =
                                            Dict.get plot.id model.builtPlots
                                    in
                                    OpenPlotBuilderP2
                                        { plot = plot
                                        , existingDoc = Maybe.map .doc existing
                                        , existingBricks = Maybe.map .brickCount existing |> Maybe.withDefault 0
                                        }

                                Nothing ->
                                    P2BuildPlot

                        p2HudActions =
                            { onSteer = P2Steer
                            , onRaiseSail = P2RaiseSail
                            , onLowerSail = P2LowerSail
                            , onToggleMute = ToggleMute
                            , onToggleMusic = ToggleMusic
                            , onToggleHelp = ToggleHelp
                            , onRestart = callbacks.onRestartCourse
                            , onExit = callbacks.onReturnToShipyard
                            , onDropAnchor = P2DropAnchor
                            , onFire = P2FireCannons
                            , onLandParty = P2LandParty
                            , onReturnToShip = P2ReturnToShip
                            , onWalk = P2Walk
                            , onOpenTrade = P2OpenTrade
                            , onCloseTrade = P2CloseTrade
                            , onConfirmDefaultTrade = P2ConfirmDefaultTrade
                            , onBuyGood = P2BuyGood
                            , onSellGood = P2SellGood
                            , onBuildPlot = p2OnBuildPlotMsg
                            }

                        crewOf party =
                            case party of
                                Ashore shore ->
                                    [ shore ]

                                Aboard ->
                                    []

                        hasActiveBuilder =
                            builders.p1Builder /= Nothing || builders.p2Builder /= Nothing || model.p1Building || model.p2Building

                        showMerged =
                            model.dynamicSplit
                                && model.hotSeatMerged
                                && not hasActiveBuilder
                                && not model.tradeOpen
                                && not p2.tradeOpen
                                && not model.showHelp
                                && (Hull.wrecked model.hull == Hull.wrecked p2.hull)

                        mergedBand =
                            case model.band of
                                Just _ ->
                                    model.band

                                Nothing ->
                                    p2.band

                        mergedP2Status =
                            viewMergedP2Hud model p2 p2NearbyPlot p2OnBuildPlotMsg

                        half1Class =
                            if isWide then
                                "relative w-1/2 h-full overflow-hidden border-r-2 border-brand-yellow"

                            else
                                "relative w-full h-1/2 overflow-hidden border-b-2 border-brand-yellow"

                        half2Class =
                            if isWide then
                                "relative w-1/2 h-full overflow-hidden"

                            else
                                "relative w-full h-1/2 overflow-hidden"

                        p1HalfNode =
                            case builders.p1Builder of
                                Just builderHtml ->
                                    div
                                        [ Attr.class half1Class
                                        , Attr.attribute "data-testid" "p1-plot-builder-half"
                                        , Attr.style "transform" "translateZ(0)"
                                        ]
                                        [ builderHtml ]

                                Nothing ->
                                    renderPlayerHalf
                                        { containerClass = half1Class
                                        , canvasKey = "world-p1"
                                        , pointerFire = PointerFire
                                        , vpWidth = halfW
                                        , vpHeight = halfH
                                        , state = model.state
                                        , follow = model.follow
                                        , hull = model.hull
                                        , sailLevel = model.sailLevel
                                        , anchored = model.anchored
                                        , landParty = model.landParty
                                        , remoteCrews = crewOf p2.landParty
                                        , band = model.band
                                        , cannonCooldown = model.cannonCooldown
                                        , touchShoot = model.touchShoot
                                        , tilt = model.tilt
                                        , toast = Maybe.map Tuple.first model.toast
                                        , rockTimer = model.rockTimer
                                        , seaStrain = model.seaStrain
                                        , showHelp = model.showHelp
                                        , room = Nothing
                                        , tradeOpen = model.tradeOpen
                                        , tradeCursor = model.tradeCursor
                                        , xboxConnected = model.gamepad.connected
                                        , nearbyPlot = p1Actions.nearbyPlot
                                        , hudActions = p1Actions.hudActions
                                        , badge = Just { testId = "p1-badge", label = "P1", color = "#38bdf8", fallback = "WASD" }
                                        }
                                        |> Html.map builders.mapSail

                        p2HalfNode =
                            case builders.p2Builder of
                                Just builderHtml ->
                                    div
                                        [ Attr.class half2Class
                                        , Attr.attribute "data-testid" "p2-plot-builder-half"
                                        , Attr.style "transform" "translateZ(0)"
                                        ]
                                        [ builderHtml ]

                                Nothing ->
                                    renderPlayerHalf
                                        { containerClass = half2Class
                                        , canvasKey = "world-p2"
                                        , pointerFire = P2PointerFire
                                        , vpWidth = halfW
                                        , vpHeight = halfH
                                        , state = p2.state
                                        , follow = p2.follow
                                        , hull = p2.hull
                                        , sailLevel = p2.sailLevel
                                        , anchored = p2.anchored
                                        , landParty = p2.landParty
                                        , remoteCrews = crewOf model.landParty
                                        , band = p2.band
                                        , cannonCooldown = p2.cannonCooldown
                                        , touchShoot = False
                                        , tilt = { available = False, enabled = False }
                                        , toast = Maybe.map Tuple.first p2.toast
                                        , rockTimer = p2.rockTimer
                                        , seaStrain = p2.seaStrain
                                        , showHelp = False
                                        , room = Nothing
                                        , tradeOpen = p2.tradeOpen
                                        , tradeCursor = p2.tradeCursor
                                        , xboxConnected = p2.gamepad.connected
                                        , nearbyPlot = p2NearbyPlot
                                        , hudActions = p2HudActions
                                        , badge = Just { testId = "p2-badge", label = "P2", color = "#f43f5e", fallback = "ARROWS" }
                                        }
                                        |> Html.map builders.mapSail
                    in
                    if showMerged then
                        [ div [ Attr.class "relative w-full h-full overflow-hidden", Attr.attribute "data-testid" "hotseat-merged-viewport" ]
                            [ renderPlayerHalf
                                { containerClass = "relative w-full h-full overflow-hidden"
                                , canvasKey = "world-p1"
                                , pointerFire = PointerFire
                                , vpWidth = model.viewportWidth
                                , vpHeight = model.viewportHeight
                                , state = model.state
                                , follow = model.sharedFollow
                                , hull = model.hull
                                , sailLevel = model.sailLevel
                                , anchored = model.anchored
                                , landParty = model.landParty
                                , remoteCrews = crewOf p2.landParty
                                , band = mergedBand
                                , cannonCooldown = model.cannonCooldown
                                , touchShoot = model.touchShoot
                                , tilt = model.tilt
                                , toast =
                                    case ( model.toast, p2.toast ) of
                                        ( Just ( t, _ ), _ ) ->
                                            Just t

                                        ( Nothing, Just ( t, _ ) ) ->
                                            Just t

                                        _ ->
                                            Nothing
                                , rockTimer = model.rockTimer
                                , seaStrain = model.seaStrain
                                , showHelp = model.showHelp
                                , room = Nothing
                                , tradeOpen = model.tradeOpen
                                , tradeCursor = model.tradeCursor
                                , xboxConnected = model.gamepad.connected
                                , nearbyPlot = p1Actions.nearbyPlot
                                , hudActions = p1Actions.hudActions
                                , badge = Just { testId = "p1-badge", label = "P1", color = "#38bdf8", fallback = "WASD" }
                                }
                            , mergedP2Status
                            ]
                            |> Html.map builders.mapSail
                        ]

                    else
                        [ p1HalfNode, p2HalfNode ]
    in
    div
        [ Attr.class
            ("is-racing fixed inset-0 overflow-hidden bg-brand select-none font-sans"
                ++ (if model.player2 /= Nothing && not (model.dynamicSplit && model.hotSeatMerged && builders.p1Builder == Nothing && builders.p2Builder == Nothing && not model.p1Building && not model.p2Building) then
                        if isWide then
                            " flex flex-row"

                        else
                            " flex flex-col"

                    else
                        ""
                   )
            )
        , Attr.attribute "data-testid"
            (case model.player2 of
                Just p2 ->
                    if model.dynamicSplit && model.hotSeatMerged && builders.p1Builder == Nothing && builders.p2Builder == Nothing && not model.p1Building && not model.p2Building && not model.tradeOpen && not p2.tradeOpen && not model.showHelp && (Hull.wrecked model.hull == Hull.wrecked p2.hull) then
                        "hotseat-merged-shell"

                    else
                        "hotseat-split-viewports"

                Nothing ->
                    "solo-sail-viewport"
            )

        -- A tap anywhere in the race starts tilt steering where the phone
        -- still has to ask for the sensor (iOS), see tilt-steer.js.
        , Attr.attribute "data-tilt-start" ""
        ]
        (viewportNodes
            ++ [ (if graphicsGaveUp model.graphics then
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
                 )
                    |> Html.map builders.mapSail

               -- Hidden under the open room QR dialog, which sits in the HUD's
               -- lower layer: the roster would cover its QR code.
               , (if model.showRoomQr then
                    text ""

                  else
                    lobbyRoster model.language model.connection maybeRoom
                 )
                    |> Html.map builders.mapSail
               , viewConnectionBanner model callbacks.onReturnToShipyard maybeRoom
                    |> Html.map builders.mapSail
               ]
        )


viewMergedP2Hud : SailModel -> PlayerTwo -> Maybe IslandDressing.PlotPlan -> SailMsg -> Html SailMsg
viewMergedP2Hud model p2 p2NearbyPlot p2OnBuildPlotMsg =
    let
        hullPct =
            if Hull.wrecked p2.hull then
                0

            else
                Hull.percent p2.hull

        ashore =
            isP2Ashore p2

        canLand =
            p2.landParty
                == Aboard
                && LandParty.canLand (p2LandingFacts model p2)

        harbourAtP2 =
            intactHarbourAtState model p2.anchored p2.state

        actionBtn msg label icon =
            button
                [ Attr.type_ "button"
                , onClick msg
                , Attr.title label
                , Attr.attribute "aria-label" label
                , Attr.class "w-8 h-8 rounded-lg bg-white/10 hover:bg-white/20 text-white flex items-center justify-center cursor-pointer"
                ]
                [ icon |> FeatherIcons.withSize 14 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ] ]
    in
    div
        [ Attr.attribute "data-testid" "merged-p2-hud"
        , Attr.class "absolute top-24 left-2 z-30 flex items-center gap-2 px-2.5 py-1.5 rounded-xl border border-rose-400/70 bg-slate-950/85 shadow-lg pointer-events-auto"
        ]
        [ div [ Attr.attribute "data-testid" "p2-badge", Attr.class "flex items-center gap-1.5" ]
            [ span [ Attr.class "w-2.5 h-2.5 rounded-full bg-rose-500 shrink-0" ] []
            , span [ Attr.class "text-xs font-black text-white" ] [ text "P2" ]
            , XboxHints.smallHintOrIcon p2.gamepad.connected
                BtnLS
                (span [ Attr.class "text-xs font-mono text-slate-400" ] [ text "[ARROWS]" ])
            ]
        , div [ Attr.class "w-14 h-2 rounded-full bg-slate-700 overflow-hidden" ]
            [ div
                [ Attr.class
                    ("h-full transition-all "
                        ++ (if hullPct > 50 then
                                "bg-emerald-400"

                            else if hullPct > 25 then
                                "bg-amber-400"

                            else
                                "bg-rose-500"
                           )
                    )
                , Attr.style "width" (String.fromInt hullPct ++ "%")
                ]
                []
            ]
        , if not ashore then
            actionBtn P2FireCannons (T.fireTitle model.language) FeatherIcons.crosshair

          else
            text ""
        , if not ashore then
            actionBtn P2DropAnchor
                (if p2.anchored then
                    T.weighAnchor model.language

                 else
                    T.dropAnchor model.language
                )
                FeatherIcons.anchor

          else
            text ""
        , if canLand then
            actionBtn P2LandParty (T.landPartyButton model.language) FeatherIcons.navigation

          else if ashore then
            actionBtn P2ReturnToShip (T.returnToShipButton model.language) FeatherIcons.anchor

          else
            text ""
        , case p2NearbyPlot of
            Just plot ->
                actionBtn p2OnBuildPlotMsg (T.buildPlotButton model.language (Dict.member plot.id model.builtPlots)) FeatherIcons.tool

            Nothing ->
                text ""
        , if harbourAtP2 /= Nothing then
            actionBtn P2OpenTrade (T.tradeButton model.language) FeatherIcons.shoppingBag

          else
            text ""
        ]


{-| The room's connection banner (`Game.MultiplayerUI.viewConnectionBanner`)
while in a room: the host lost (with its countdown, Continue solo and Leave),
the room reconnecting, or this page taking it over (again with Continue solo
and Leave). A change of host is
announced by an iconized HUD toast instead (`setConnection`), not here too.
-}
viewConnectionBanner : SailModel -> SailMsg -> Maybe RoomState -> Html SailMsg
viewConnectionBanner model onLeave maybeRoom =
    let
        connection =
            model.connection
    in
    case maybeRoom of
        Just _ ->
            MultiplayerUI.viewConnectionBannerWithHints
                -- The controller's buttons for it (`connectionPadAction`).
                (if model.gamepad.connected then
                    Just { continueSolo = BtnStart, leave = BtnView }

                 else
                    Nothing
                )
                { connection =
                    { connection
                        | change = Multiplayer.NoChange

                        -- No countdown until the clock is read (`ConnectionClock`).
                        , deadlineMs =
                            if model.connectionNowMs > 0 then
                                connection.deadlineMs

                            else
                                Nothing
                    }
                , nowMs = model.connectionNowMs
                , labels = T.connectionLabels model.language
                , onContinueSolo = ContinueSolo
                , onLeave = onLeave
                }

        Nothing ->
            text ""


{-| Who is in the room, while it waits in its lobby: every seat, with the
name of the player in it or an open seat. It sits above the start hint, and
in landscape between the steering and the sail buttons.
-}
lobbyRoster : Language -> Multiplayer.Connection -> Maybe RoomState -> Html SailMsg
lobbyRoster language connection maybeRoom =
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
                            (List.map (rosterSeat language connection room) (List.range 1 room.maxPlayers))
                        ]

                _ ->
                    text ""

        Nothing ->
            text ""


rosterSeat : Language -> Multiplayer.Connection -> RoomState -> Int -> Html msg
rosterSeat language connection room slot =
    case List.filter (\p -> p.slot == slot) room.players |> List.head of
        Just p ->
            if not (Multiplayer.seatConnected connection slot) then
                -- A crewmate who dropped out: the room keeps the seat
                -- for about a minute while it reconnects.
                span
                    [ Attr.class "px-2 py-0.5 rounded-lg text-xs font-semibold border border-dashed border-slate-600 bg-slate-950/60 text-slate-400 opacity-60 truncate max-w-[12rem]"
                    , Attr.title (T.slotLabel language slot)
                    , Attr.attribute "data-testid" "roster-seat-dropped"
                    ]
                    [ text (p.name ++ " · " ++ T.seatReconnecting language) ]

            else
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
