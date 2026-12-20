module GamepadTest exposing (suite)

{-| Unit tests for gamepad control in Brick Sails (`Pages.Sail`, `Main`,
`Sails.HUD`, `Sails.I18n`): steering and `combatTurnTarget` clearing, sail
hoist/reef, firing cannons, anchor, harbour trading, landing party ashore walk,
wrecked restart, help modal, WebGL-lost gating, and Shipyard start.
-}

import Dict
import Expect
import Game.Gamepad as Gamepad
import Game.MoveMode exposing (StepSize(..))
import Game.Quality exposing (QualityMode(..), QualityTier(..))
import Html exposing (Html)
import Html.Attributes as Attr
import I18n exposing (Language(..))
import LDraw.Document as Document
import Main exposing (Flags, Model, Msg(..))
import Math.Vector3 as Vec3 exposing (vec3)
import Pages.Build as Build exposing (BuilderTab(..))
import Pages.Sail as Sail exposing (SailModel, SailMsg(..))
import Pages.Shipyard as Shipyard exposing (PlayMode(..), ShipyardFocus(..))
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.Editor as Editor
import Sails.HUD as HUD exposing (Side(..))
import Sails.Hull as Hull
import Sails.I18n as T
import Sails.LandParty as LandParty exposing (Party(..), Stage(..))
import Sails.Physics as Physics
import Sails.Trading as Trading
import Sails.Types exposing (Island, IslandRole(..), ViewMode(..))
import Set
import Studio.Core as Core
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector


connectedPad : Gamepad.State
connectedPad =
    let
        empty =
            Gamepad.empty
    in
    { empty | connected = True }


noEdges : Gamepad.Edges
noEdges =
    Gamepad.noEdges


freshSail : SailModel
freshSail =
    let
        m =
            List.foldl
                (\_ x -> Tuple.first (Sail.update (Tick (1000 / 60)) x))
                (Sail.initSail En Boats.default Archipelago.defaultCourse True Nothing { available = False, enabled = False } 800 600)
                (List.range 1 200)
    in
    { m | cannonCooldown = 0 }


applySail : SailMsg -> SailModel -> SailModel
applySail msg m =
    Tuple.first (Sail.update msg m)


flags : Flags
flags =
    { savedAudioMuted = True
    , savedLeaderboardJson = ""
    , ldrawBase = "https://catalog.palikkaharrastajat.fi/raw"
    , ldrawFallbackBase = "https://catalog.palikkaharrastajat.fi/raw"
    , initialHash = ""
    , predecodedInitialBytes = Nothing
    , language = "en"
    , supportsPointerEvents = True
    , baseUrl = "https://ohoi.palikkaharrastajat.fi/"
    , reducedMotion = False
    }


landableIsland : Maybe Island
landableIsland =
    freshSail.course.islands
        |> List.indexedMap Tuple.pair
        |> List.filter
            (\( i, isl ) ->
                let
                    spot =
                        vec3 (isl.x + isl.radius + Physics.boatRadius + 2) 0 isl.z
                in
                isl.role
                    /= Skerry
                    && (LandParty.landingIsland freshSail.course.islands spot |> Maybe.map Tuple.first)
                    == Just i
            )
        |> List.head
        |> Maybe.map Tuple.second


hudWithHelp : Language -> HUD.HudConfig ()
hudWithHelp lang =
    let
        course =
            Archipelago.defaultCourse
    in
    { progress = Physics.initProgress course
    , course = course
    , state = Physics.initSailingState course
    , cameraYaw = 0
    , cannonReady = True
    , touchShoot = False
    , audioMuted = False
    , musicMuted = False
    , tilt = { available = False, enabled = False }
    , toast = Nothing
    , sailLevel = Physics.defaultSailLevel
    , wind = course.wind
    , weather = Nothing
    , flash = 0
    , hull = Hull.fresh
    , hazards = { rocks = False, pounding = False }
    , language = lang
    , isMobile = False
    , canAnchor = False
    , isAnchored = False
    , canLand = False
    , ashore = False
    , showHelp = True
    , room = Nothing
    , canTrade = False
    , tradeModal = Nothing
    , canBuildPlot = Nothing
    , xboxConnected = False
    , tradeCursor = 0
    , actions =
        { onSteer = \_ _ -> ()
        , onRaiseSail = ()
        , onLowerSail = ()
        , onToggleMute = ()
        , onToggleMusic = ()
        , onToggleHelp = ()
        , onRestart = ()
        , onExit = ()
        , onDropAnchor = ()
        , onFire = ()
        , onLandParty = ()
        , onReturnToShip = ()
        , onWalk = \_ -> ()
        , onOpenTrade = ()
        , onCloseTrade = ()
        , onConfirmDefaultTrade = ()
        , onBuyGood = \_ -> ()
        , onSellGood = \_ -> ()
        , onBuildPlot = ()
        }
    }


shipyardViewOf : Model -> Html Msg
shipyardViewOf m =
    Shipyard.viewShipyard
        { boat = m.boat
        , mesh = Dict.get m.boat.name m.meshes
        , loading = Nothing
        , loadError = m.loadError
        , course = m.course
        , chart = m.chart
        , time = m.shipyardTime
        , audioMuted = m.audioMuted
        , viewportWidth = m.viewportWidth
        , viewportHeight = m.viewportHeight
        , roomCode = m.roomCodeInput
        , language = m.language
        , hulls = List.map (\b -> { id = b.id, name = b.id }) Editor.bases
        , canEditShip = False
        , selection = m.selection
        , difficulty = m.difficulty
        , seedText = m.seedText
        , seedEditing = m.seedEditing
        , hasSavedGame = m.savedGame /= Nothing
        , motionPaused = m.shipyardMotionPaused
        , helpOpen = m.shipyardHelpOpen
        , playMode = m.playMode
        , activeSlot = m.activeSlot
        , playerOneName = T.boatName m.language m.boat.name
        , playerTwoName = T.boatName m.language (Maybe.withDefault m.boat m.playerTwoBoat).name
        , fourthFraming = m.fourthFraming
        , pvpShooting = m.pvpShooting
        , dynamicSplit = m.dynamicSplit
        , unsinkableHull = m.unsinkableHull
        , freeBuilding = m.freeBuilding
        , qualityMode = m.qualityMode
        , effectiveQuality = Balanced
        , musicMuted = m.musicMuted
        , isFullscreen = m.isFullscreen
        , xboxConnected = Gamepad.isConnected m.gamepad
        , xboxFocus = Just m.shipyardFocus
        , actions =
            { onStartSailing = StartSailing
            , onContinueSavedGame = ContinueSavedGame
            , onDeleteSavedGame = DeleteSavedGame
            , onJoinMultiplayer = JoinMultiplayer
            , onRoomCodeChanged = RoomCodeChanged
            , onScanRoomCode = ScanRoomCode
            , onToggleMute = Main.ToggleMute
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
            , onToggleMusic = Main.ToggleMusic
            , onToggleFullscreen = ToggleFullscreen
            }
        }


suite : Test
suite =
    describe "Brick Sails gamepad support"
        [ describe "steering and combat auto-turn"
            [ test "analog left stick and D-Pad steer the boat while keyboard/touch retain precedence" <|
                \_ ->
                    let
                        stepN : Int -> SailModel -> SailModel
                        stepN n m =
                            List.foldl (\_ acc -> applySail (Tick 20) acc) m (List.range 1 n)

                        baseline =
                            stepN 20 freshSail

                        padTurned =
                            applySail (GamepadInput { connectedPad | leftX = 0.75 } noEdges) freshSail
                                |> stepN 20

                        dpadTurned =
                            applySail (GamepadInput { connectedPad | dpadLeft = True } noEdges) freshSail
                                |> stepN 20

                        keyOverridesPad =
                            applySail (GamepadInput { connectedPad | leftX = 1.0 } noEdges) freshSail
                                |> applySail (KeyDown "ArrowLeft")
                                |> stepN 20
                    in
                    Expect.all
                        [ \_ -> Expect.greaterThan 0.1 (abs (padTurned.state.heading - baseline.state.heading))
                        , \_ -> Expect.greaterThan 0.1 (abs (dpadTurned.state.heading - baseline.state.heading))
                        , \_ ->
                            Expect.notEqual
                                (padTurned.state.heading > baseline.state.heading)
                                (keyOverridesPad.state.heading > baseline.state.heading)
                        ]
                        ()
            , test "manual gamepad steering clears combatTurnTarget" <|
                \_ ->
                    let
                        aimed =
                            { freshSail | combatTurnTarget = Just 90.0 }

                        steered =
                            applySail (GamepadInput { connectedPad | leftX = 0.5 } noEdges) aimed
                                |> applySail (Tick 0.02)
                    in
                    Expect.equal Nothing steered.combatTurnTarget
            ]
        , describe "sails, cannons and anchor"
            [ test "RB and D-Pad Up raise sail; LB and D-Pad Down lower sail" <|
                \_ ->
                    let
                        loweredOnce =
                            applySail (GamepadInput { connectedPad | lb = True } { noEdges | lb = True }) freshSail

                        loweredTwice =
                            applySail (GamepadInput { connectedPad | dpadDown = True } { noEdges | dpadDown = True }) loweredOnce

                        raisedOnce =
                            applySail (GamepadInput { connectedPad | rb = True } { noEdges | rb = True }) loweredTwice

                        raisedTwice =
                            applySail (GamepadInput { connectedPad | dpadUp = True } { noEdges | dpadUp = True }) raisedOnce
                    in
                    Expect.all
                        [ \_ -> Expect.equal (freshSail.sailLevel - 1) loweredOnce.sailLevel
                        , \_ -> Expect.equal (freshSail.sailLevel - 2) loweredTwice.sailLevel
                        , \_ -> Expect.equal (freshSail.sailLevel - 1) raisedOnce.sailLevel
                        , \_ -> Expect.equal freshSail.sailLevel raisedTwice.sailLevel
                        ]
                        ()
            , test "Left Stick forward/backward raises and lowers sails for P1 and P2 while diagonal horizontal steering ignores vertical noise" <|
                \_ ->
                    let
                        hotSeatSail =
                            Sail.enableHotSeat Boats.default freshSail

                        p1Lowered =
                            applySail (GamepadInput { connectedPad | leftY = 0.8 } { noEdges | stickDown = True }) hotSeatSail

                        p1Raised =
                            applySail (GamepadInput { connectedPad | leftY = -0.8 } { noEdges | stickUp = True }) p1Lowered

                        p1HorizontalDominant =
                            applySail (GamepadInput { connectedPad | leftX = 0.95, leftY = -0.56 } { noEdges | stickUp = True }) p1Lowered

                        p2Lowered =
                            applySail (GamepadInputP2 { connectedPad | slot = 1, leftY = 0.8 } { noEdges | stickDown = True }) p1Raised

                        p2Raised =
                            applySail (GamepadInputP2 { connectedPad | slot = 1, leftY = -0.8 } { noEdges | stickUp = True }) p2Lowered
                    in
                    Expect.all
                        [ \_ -> Expect.equal (freshSail.sailLevel - 1) p1Lowered.sailLevel
                        , \_ -> Expect.equal freshSail.sailLevel p1Raised.sailLevel
                        , \_ -> Expect.equal p1Lowered.sailLevel p1HorizontalDominant.sailLevel
                        , \_ -> Expect.equal (Just (freshSail.sailLevel - 1)) (Maybe.map .sailLevel p2Lowered.player2)
                        , \_ -> Expect.equal (Just freshSail.sailLevel) (Maybe.map .sailLevel p2Raised.player2)
                        ]
                        ()
            , test "RT edge and X fire cannons" <|
                \_ ->
                    let
                        firedRt =
                            applySail (GamepadInput { connectedPad | rt = 0.8 } { noEdges | rt = True }) freshSail

                        firedX =
                            applySail (GamepadInput { connectedPad | x = True } { noEdges | x = True }) freshSail
                    in
                    Expect.all
                        [ \_ -> Expect.greaterThan 0 (List.length firedRt.cannonballs)
                        , \_ -> Expect.greaterThan 0 (List.length firedX.cannonballs)
                        ]
                        ()
            , test "B drops and weighs anchor, and A drops anchor when open at sea" <|
                \_ ->
                    let
                        droppedB =
                            applySail (GamepadInput { connectedPad | b = True } { noEdges | b = True }) freshSail

                        weighedB =
                            applySail (GamepadInput { connectedPad | b = True } { noEdges | b = True }) droppedB

                        droppedA =
                            applySail (GamepadInput { connectedPad | a = True } { noEdges | a = True }) freshSail
                    in
                    Expect.all
                        [ \_ -> Expect.equal True droppedB.anchored
                        , \_ -> Expect.equal False weighedB.anchored
                        , \_ -> Expect.equal True droppedA.anchored
                        ]
                        ()
            ]
        , describe "harbour trading"
            [ test "A opens trade at an intact harbour, confirms default trade, and B closes trade" <|
                \_ ->
                    case List.head freshSail.course.waypoints of
                        Nothing ->
                            Expect.fail "expected at least one harbour waypoint"

                        Just wp ->
                            let
                                st =
                                    freshSail.state

                                prog =
                                    freshSail.progress

                                docked =
                                    { freshSail
                                        | anchored = True
                                        , state = { st | position = wp.position, speed = 0 }
                                        , progress = { prog | coins = 100 }
                                    }

                                opened =
                                    applySail (GamepadInput { connectedPad | a = True } { noEdges | a = True }) docked

                                closedB =
                                    applySail (GamepadInput { connectedPad | b = True } { noEdges | b = True }) opened

                                confirmedA =
                                    applySail (GamepadInput { connectedPad | a = True } { noEdges | a = True }) opened
                            in
                            Expect.all
                                [ \_ -> Expect.equal True opened.tradeOpen
                                , \_ -> Expect.equal False closedB.tradeOpen
                                , \_ -> Expect.equal False confirmedA.tradeOpen
                                , \_ -> Expect.notEqual docked.trading confirmedA.trading
                                ]
                                ()
            ]
        , describe "landing party ashore"
            [ test "Y lands when anchored near island, stick/triggers walk ashore, and Y or B returns to ship" <|
                \_ ->
                    case landableIsland of
                        Nothing ->
                            Expect.fail "expected a landable island"

                        Just isl ->
                            let
                                st =
                                    freshSail.state

                                anchoredNear =
                                    { freshSail
                                        | anchored = True
                                        , state = { st | position = vec3 (isl.x + isl.radius + Physics.boatRadius + 2) 0 isl.z, speed = 0 }
                                    }

                                landed =
                                    applySail (GamepadInput { connectedPad | y = True } { noEdges | y = True }) anchoredNear

                                walking =
                                    case landed.landParty of
                                        Ashore shore ->
                                            let
                                                onFoot =
                                                    { landed | landParty = Ashore { shore | stage = OnFoot } }
                                                        |> applySail (GamepadInput { connectedPad | rt = 0.8, leftX = 0.6 } noEdges)
                                                        |> applySail (Tick 50)
                                            in
                                            onFoot

                                        Aboard ->
                                            landed

                                returning =
                                    applySail (GamepadInput { connectedPad | b = True } { noEdges | b = True }) walking
                            in
                            Expect.all
                                [ \_ ->
                                    case landed.landParty of
                                        Ashore _ ->
                                            Expect.pass

                                        Aboard ->
                                            Expect.fail "expected party to land"
                                , \_ ->
                                    case ( landed.landParty, walking.landParty ) of
                                        ( Ashore sBefore, Ashore sAfter ) ->
                                            Expect.greaterThan 0 (Vec3.distance sBefore.position sAfter.position)

                                        _ ->
                                            Expect.fail "expected party ashore while walking"
                                , \_ ->
                                    case returning.landParty of
                                        Ashore shore ->
                                            Expect.equal Returning shore.stage

                                        Aboard ->
                                            Expect.fail "expected party to be returning"
                                ]
                                ()
            ]
        , describe "wreck, help modal, WebGL loss and Shipyard start"
            [ test "A or Start restarts a wrecked voyage" <|
                \_ ->
                    let
                        h0 =
                            freshSail.hull

                        wrecked =
                            { freshSail | hull = { h0 | health = 0 } }

                        restarted =
                            applySail (GamepadInput { connectedPad | a = True } { noEdges | a = True }) wrecked
                    in
                    Expect.equal False (Hull.wrecked restarted.hull)
            , test "Back/Start opens help and B closes it; WebGL loss only allows help toggle" <|
                \_ ->
                    let
                        openedHelp =
                            applySail (GamepadInput { connectedPad | back = True } { noEdges | back = True }) freshSail

                        closedHelp =
                            applySail (GamepadInput { connectedPad | b = True } { noEdges | b = True }) openedHelp

                        lost =
                            applySail GraphicsLost freshSail

                        lostFireIgnored =
                            applySail (GamepadInput { connectedPad | x = True } { noEdges | x = True }) lost

                        lostHelpOpened =
                            applySail (GamepadInput { connectedPad | back = True } { noEdges | back = True }) lost
                    in
                    Expect.all
                        [ \_ -> Expect.equal True openedHelp.showHelp
                        , \_ -> Expect.equal False closedHelp.showHelp
                        , \_ -> Expect.equal [] lostFireIgnored.cannonballs
                        , \_ -> Expect.equal True lostHelpOpened.showHelp
                        ]
                        ()
            , test "pressing A on Shipyard starts sailing without immediately dropping anchor on held A" <|
                \_ ->
                    let
                        startModel =
                            Tuple.first (Main.init flags)

                        ( afterStart, _ ) =
                            Main.update (GamepadUpdated { connectedPad | a = True }) startModel

                        ( afterHeldNextFrame, _ ) =
                            Main.update (GamepadUpdated { connectedPad | a = True, leftX = 0.4 }) afterStart
                    in
                    Expect.all
                        [ \_ -> Expect.equal ViewSailing afterStart.viewMode
                        , \_ -> Expect.equal (Just False) (Maybe.map .anchored afterStart.sailModel)
                        , \_ -> Expect.equal (Just False) (Maybe.map .anchored afterHeldNextFrame.sailModel)
                        ]
                        ()
            , test "HUD help modal renders gamepad controls in Finnish and English" <|
                \_ ->
                    Expect.all
                        [ \_ ->
                            Query.fromHtml (HUD.viewHud (hudWithHelp Fi))
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "help-gamepad") ]
                                |> Query.has [ Selector.text (T.gamepadHelp Fi) ]
                        , \_ ->
                            Query.fromHtml (HUD.viewHud (hudWithHelp En))
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "help-gamepad") ]
                                |> Query.has [ Selector.text (T.gamepadHelp En) ]
                        ]
                        ()
            ]
        , describe "Shipyard Xbox hints and navigation"
            [ test "Xbox hints render on Shipyard when connected and hide when disconnected" <|
                \_ ->
                    let
                        baseModel =
                            Tuple.first (Main.init flags)

                        ( connectedModel, _ ) =
                            Main.update (GamepadUpdated connectedPad) baseModel

                        ( hotSeatConnected, _ ) =
                            Main.update (SetPlayMode HotSeatTwoPlayer) connectedModel

                        hint : String -> Selector.Selector
                        hint code =
                            Selector.attribute (Attr.attribute "data-xbox-hint" code)
                    in
                    Expect.all
                        [ \_ ->
                            Query.fromHtml (shipyardViewOf baseModel)
                                |> Query.findAll [ Selector.attribute (Attr.attribute "data-xbox-hint" "A") ]
                                |> Query.count (Expect.equal 0)
                        , \_ ->
                            Query.fromHtml (shipyardViewOf connectedModel)
                                |> Query.has [ hint "A", hint "X", hint "View", hint "Start" ]
                        , \_ ->
                            Query.fromHtml (shipyardViewOf hotSeatConnected)
                                |> Query.has [ hint "LB", hint "RB", hint "A" ]
                        , \_ ->
                            Query.fromHtml (shipyardViewOf connectedModel)
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "sail-action-button") ]
                                |> Query.has [ Selector.style "outline" "3px solid #FAC80A" ]
                        ]
                        ()
            , test "D-Pad navigation moves Shipyard focus across controls" <|
                \_ ->
                    let
                        baseModel =
                            Tuple.first (Main.init flags)

                        ( padOn, _ ) =
                            Main.update (GamepadUpdated connectedPad) baseModel

                        ( movedUp, _ ) =
                            Main.update (GamepadUpdated { connectedPad | dpadUp = True }) padOn

                        ( movedDown, _ ) =
                            Main.update (GamepadUpdated { connectedPad | dpadDown = True }) (Tuple.first (Main.update (GamepadUpdated connectedPad) movedUp))
                    in
                    Expect.all
                        [ \_ -> Expect.equal FocusSail padOn.shipyardFocus
                        , \_ -> Expect.notEqual FocusSail movedUp.shipyardFocus
                        , \_ -> Expect.notEqual movedUp.shipyardFocus movedDown.shipyardFocus
                        ]
                        ()
            ]
        , describe "HUD, Trade modal and Wrecked Xbox hints"
            [ test "HUD shows Xbox badges, visible RT fire hint on desktop, Trade cursor outline & wrecked hints" <|
                \_ ->
                    let
                        baseHud =
                            hudWithHelp En

                        xboxHud =
                            { baseHud | showHelp = False, xboxConnected = True }

                        anchoredLandHud =
                            { xboxHud | isAnchored = True, canLand = True }

                        wreckedHtml =
                            HUD.viewWreckedWith True En { onRestart = (), onExit = () }

                        tradeDocked =
                            case List.head freshSail.course.waypoints of
                                Nothing ->
                                    { freshSail | tradeOpen = True }

                                Just wp ->
                                    let
                                        st =
                                            freshSail.state

                                        prog =
                                            freshSail.progress
                                    in
                                    { freshSail
                                        | anchored = True
                                        , state = { st | position = wp.position, speed = 0 }
                                        , progress = { prog | coins = 120 }
                                    }
                                        |> applySail (GamepadInput { connectedPad | a = True } { noEdges | a = True })

                        cursorMoved =
                            applySail (GamepadInput { connectedPad | dpadRight = True } { noEdges | dpadRight = True }) tradeDocked

                        boughtX =
                            applySail (GamepadInput { connectedPad | x = True } { noEdges | x = True }) tradeDocked

                        soldY =
                            applySail (GamepadInput { connectedPad | y = True } { noEdges | y = True }) boughtX

                        hint : String -> Selector.Selector
                        hint code =
                            Selector.attribute (Attr.attribute "data-xbox-hint" code)
                    in
                    Expect.all
                        [ \_ ->
                            Query.fromHtml (HUD.viewHud xboxHud)
                                |> Query.has [ hint "B", hint "RT", hint "Start", hint "LS", hint "DPadLR" ]
                        , \_ ->
                            Query.fromHtml (HUD.viewHud anchoredLandHud)
                                |> Query.has [ hint "View", hint "Y", hint "B" ]
                        , \_ ->
                            Query.fromHtml (HUD.viewHud xboxHud)
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "fire-button") ]
                                |> Query.has [ Selector.class "flex" ]
                        , \_ ->
                            Query.fromHtml wreckedHtml
                                |> Query.has [ hint "A", hint "B" ]
                        , \_ -> Expect.equal 1 cursorMoved.tradeCursor
                        , \_ -> Expect.notEqual tradeDocked.trading boughtX.trading
                        , \_ -> Expect.lessThan tradeDocked.progress.coins boughtX.progress.coins
                        , \_ -> Expect.greaterThan boughtX.progress.coins soldY.progress.coins
                        ]
                        ()
            ]
        , describe "Builder Xbox controls in ShipMode and PlotMode"
            [ test "ShipMode exposes Xbox hints, cycles tabs, adds/deletes bricks, cycles step size on L3, and orbits on RS" <|
                \_ ->
                    case Editor.bases of
                        base :: _ ->
                            let
                                cfg =
                                    { ldrawBase = ""
                                    , ldrawFallbackBase = ""
                                    , supportsPointerEvents = True
                                    , language = En
                                    , width = 1024
                                    , height = 768
                                    }

                                initial =
                                    Build.init cfg base base.document
                                        |> Tuple.first
                                        |> Build.setXboxConnected True

                                ( tabbed, _, _ ) =
                                    Build.handleGamepad connectedPad { noEdges | rb = True } initial

                                ( added, _, _ ) =
                                    Build.handleGamepad connectedPad { noEdges | a = True } initial

                                ( step1, _, _ ) =
                                    Build.handleGamepad connectedPad { noEdges | l3 = True } added

                                ( step2, _, _ ) =
                                    Build.handleGamepad connectedPad { noEdges | l3 = True } step1

                                ( step3, _, _ ) =
                                    Build.handleGamepad connectedPad { noEdges | l3 = True } step2

                                ( deleted, _, _ ) =
                                    Build.handleGamepad connectedPad { noEdges | x = True } added

                                orbited =
                                    Build.tickGamepad 0.2 { connectedPad | rightX = 0.8, rightY = -0.5 } initial
                                        |> Tuple.first

                                countOf b =
                                    List.length (Document.flattenedPlacements (Build.document b))

                                hint : String -> Selector.Selector
                                hint code =
                                    Selector.attribute (Attr.attribute "data-xbox-hint" code)
                            in
                            Expect.all
                                [ \_ ->
                                    Query.fromHtml (Build.view initial)
                                        |> Query.has [ hint "Start", hint "R3", hint "LB", hint "RB", hint "View", hint "Y", hint "RT", hint "LT", hint "X" ]
                                , \_ -> Expect.equal AllBricksTab tabbed.activeTab
                                , \_ -> Expect.equal (countOf initial + 1) (countOf added)
                                , \_ -> Expect.equal (countOf initial) (countOf deleted)
                                , \_ -> Expect.equal ( HalfStud, Bit, Stud ) ( step1.stepSize, step2.stepSize, step3.stepSize )
                                , \_ -> Expect.greaterThan 0.01 (abs (orbited.studio.viewport.camera.azimuth - initial.studio.viewport.camera.azimuth))
                                ]
                                ()

                        [] ->
                            Expect.fail "expected at least one starter hull"
            , test "PlotMode supports Xbox hints, adding parts, L3 step size cycling, and Start opens Help with Finish/Leave/Close" <|
                \_ ->
                    let
                        cfg =
                            { ldrawBase = ""
                            , ldrawFallbackBase = ""
                            , supportsPointerEvents = True
                            , language = En
                            , width = 1024
                            , height = 768
                            }

                        plotInitial =
                            Build.initPlot cfg
                                { plotId = "test-plot"
                                , budgetCoins = 20
                                , existingBricks = 0
                                , footprintStuds = ( 6, 6 )
                                , maxHeightPlates = 24
                                }
                                Nothing
                                |> Tuple.first
                                |> Build.setXboxConnected True

                        ( addedPlotBrick, _, _ ) =
                            Build.handleGamepad connectedPad { noEdges | a = True } plotInitial

                        ( cycledStep, _, _ ) =
                            Build.handleGamepad connectedPad { noEdges | l3 = True } addedPlotBrick

                        ( helpOpened, _, helpOutcome ) =
                            Build.handleGamepad connectedPad { noEdges | start = True } addedPlotBrick

                        ( helpClosedB, _, _ ) =
                            Build.handleGamepad connectedPad { noEdges | b = True } helpOpened

                        ( _, _, finishOutcome ) =
                            Build.handleGamepad connectedPad { noEdges | a = True } helpOpened

                        ( _, _, leaveOutcome ) =
                            Build.handleGamepad connectedPad { noEdges | x = True } helpOpened

                        hint : String -> Selector.Selector
                        hint code =
                            Selector.attribute (Attr.attribute "data-xbox-hint" code)
                    in
                    Expect.all
                        [ \_ ->
                            Query.fromHtml (Build.view plotInitial)
                                |> Query.has [ hint "Start", hint "LB", hint "RB", hint "View" ]
                        , \_ -> Expect.equal 1 (Build.netCost addedPlotBrick)
                        , \_ -> Expect.equal HalfStud cycledStep.stepSize
                        , \_ -> Expect.equal ( True, Build.Stay ) ( helpOpened.helpOpen, helpOutcome )
                        , \_ -> Expect.equal False helpClosedB.helpOpen
                        , \_ ->
                            Query.fromHtml (Build.view helpOpened)
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "build-help-gamepad") ]
                                |> Query.has [ Selector.text (T.buildGamepadHelp En) ]
                        , \_ ->
                            case finishOutcome of
                                Build.Finished _ ->
                                    Expect.pass

                                _ ->
                                    Expect.fail "expected A inside Help to finish build"
                        , \_ ->
                            case leaveOutcome of
                                Build.Quit ->
                                    Expect.pass

                                _ ->
                                    Expect.fail "expected X inside Help to leave without saving"
                        ]
                        ()
            , test "Builder extra controls: unselected LS selection/category cycle, Y reselect, LT/RT zoom, Y chord 4-way turn, View duplicate, X redo, repeat, drawer jump, and R3 group lock" <|
                \_ ->
                    case Editor.bases of
                        base :: _ ->
                            let
                                cfg =
                                    { ldrawBase = ""
                                    , ldrawFallbackBase = ""
                                    , supportsPointerEvents = True
                                    , language = En
                                    , width = 1024
                                    , height = 768
                                    }

                                initial =
                                    Build.init cfg base base.document
                                        |> Tuple.first
                                        |> Build.setXboxConnected True

                                countOf b =
                                    List.length (Document.flattenedPlacements (Build.document b))

                                mainMatrices b =
                                    Document.mainPlacements (Build.document b)
                                        |> List.map .matrix

                                -- 1. Add brick, duplicate with View, deselect with B, cycle selection with LS Left, reselect with Y
                                ( added, _, _ ) =
                                    Build.handleGamepad connectedPad { noEdges | a = True } initial

                                ( duplicated, _, _ ) =
                                    Build.handleGamepad connectedPad { noEdges | back = True } added

                                ( deselected, _, _ ) =
                                    Build.handleGamepad connectedPad { noEdges | b = True } duplicated

                                ( cycledBack, _, _ ) =
                                    Build.handleGamepad { connectedPad | leftX = -0.8 } { noEdges | stickLeft = True } deselected

                                ( reselected, _, _ ) =
                                    Build.handleGamepad connectedPad { noEdges | y = True } deselected

                                -- 2. Category jump on unselected LS Down
                                ( catJumped, _, _ ) =
                                    Build.handleGamepad { connectedPad | leftY = 0.8 } { noEdges | stickDown = True } deselected

                                -- 3. Analog LT / RT zoom when unselected, ignored when selected
                                ( zoomedIn, _ ) =
                                    Build.tickGamepad 0.25 { connectedPad | rt = 0.9 } deselected

                                ( zoomedOut, _ ) =
                                    Build.tickGamepad 0.25 { connectedPad | lt = 0.9 } deselected

                                ( selectedNoZoom, _ ) =
                                    Build.tickGamepad 0.25 { connectedPad | rt = 0.9 } added

                                -- 4. Y tap rotates right; Y chord + DPad Left rotates left without extra TurnRight on release; Y chord + DPad Up tips forward
                                ( yPressed, _, _ ) =
                                    Build.handleGamepad { connectedPad | y = True } { noEdges | y = True } added

                                ( yReleasedTap, _, _ ) =
                                    Build.handleGamepad connectedPad noEdges yPressed

                                ( yHeldForChord, _, _ ) =
                                    Build.handleGamepad { connectedPad | y = True } { noEdges | y = True } added

                                ( chordLeft, _, _ ) =
                                    Build.handleGamepad { connectedPad | y = True, dpadLeft = True } { noEdges | dpadLeft = True } yHeldForChord

                                ( chordLeftReleased, _, _ ) =
                                    Build.handleGamepad connectedPad noEdges chordLeft

                                ( yHeldForTip, _, _ ) =
                                    Build.handleGamepad { connectedPad | y = True } { noEdges | y = True } added

                                ( chordTip, _, _ ) =
                                    Build.handleGamepad { connectedPad | y = True, dpadUp = True } { noEdges | dpadUp = True } yHeldForTip

                                -- 5. X deletes, B with nothing selected does nothing, View undoes when
                                -- unselected, X redoes when unselected
                                ( deletedBrick, _, _ ) =
                                    Build.handleGamepad connectedPad { noEdges | x = True } added

                                ( bOnNothing, _, _ ) =
                                    Build.handleGamepad connectedPad { noEdges | b = True } deletedBrick

                                ( undoneDelete, _, _ ) =
                                    Build.handleGamepad connectedPad { noEdges | back = True } deletedBrick

                                ( redoneDelete, _, _ ) =
                                    Build.handleGamepad connectedPad { noEdges | x = True } undoneDelete

                                -- 6. Held LS auto-repeat moves selected brick further than one step
                                ( firstNudge, _, _ ) =
                                    Build.handleGamepad { connectedPad | leftX = 0.9 } { noEdges | stickRight = True } added

                                ( repeatWait, _ ) =
                                    Build.tickGamepad 0.35 { connectedPad | leftX = 0.9 } firstNudge

                                ( repeatSecond, _ ) =
                                    Build.tickGamepad 0.15 { connectedPad | leftX = 0.9 } repeatWait

                                -- 7. AllBricksTab: RT category jump and DPad Down row jump
                                ( catalogOpened, _, _ ) =
                                    Build.handleGamepad connectedPad { noEdges | rb = True } initial

                                ( jumpedCategory, _, _ ) =
                                    Build.handleGamepad { connectedPad | rt = 0.9 } { noEdges | rt = True } catalogOpened

                                ( rowDown, _, _ ) =
                                    Build.handleGamepad { connectedPad | dpadDown = True } { noEdges | dpadDown = True } catalogOpened

                                -- 8. R3 unlocks starter hull group lock when selected
                                ( hullSelected, _, _ ) =
                                    Build.handleGamepad { connectedPad | leftX = -0.8 } { noEdges | stickLeft = True } initial

                                ( hullUnlocked, _, _ ) =
                                    Build.handleGamepad connectedPad { noEdges | r3 = True } hullSelected
                            in
                            Expect.all
                                [ \_ -> Expect.equal (countOf added + 1) (countOf duplicated)
                                , \_ -> Expect.equal False (Core.hasSelection deselected.studio)
                                , \_ -> Expect.equal True (Core.hasSelection cycledBack.studio)
                                , \_ -> Expect.equal duplicated.studio.selection reselected.studio.selection
                                , \_ -> Expect.notEqual deselected.activePart catJumped.activePart
                                , \_ -> Expect.lessThan deselected.studio.viewport.camera.distance zoomedIn.studio.viewport.camera.distance
                                , \_ -> Expect.greaterThan deselected.studio.viewport.camera.distance zoomedOut.studio.viewport.camera.distance
                                , \_ -> Expect.within (Expect.Absolute 0.0001) added.studio.viewport.camera.distance selectedNoZoom.studio.viewport.camera.distance
                                , \_ -> Expect.notEqual (mainMatrices added) (mainMatrices yReleasedTap)
                                , \_ -> Expect.notEqual (mainMatrices added) (mainMatrices chordLeft)
                                , \_ -> Expect.equal (mainMatrices chordLeft) (mainMatrices chordLeftReleased)
                                , \_ -> Expect.notEqual (mainMatrices added) (mainMatrices chordTip)
                                , \_ -> Expect.equal (Build.document deletedBrick) (Build.document bOnNothing)
                                , \_ -> Expect.equal (countOf added) (countOf undoneDelete)
                                , \_ -> Expect.equal (countOf deletedBrick) (countOf redoneDelete)
                                , \_ -> Expect.notEqual (mainMatrices firstNudge) (mainMatrices repeatSecond)
                                , \_ -> Expect.greaterThan 1 jumpedCategory.drawerCursor
                                , \_ -> Expect.greaterThan 1 rowDown.drawerCursor
                                , \_ -> Expect.equal True (Core.hasSelection hullSelected.studio)
                                , \_ -> Expect.equal False (Build.hullLocked hullUnlocked)
                                ]
                                ()

                        [] ->
                            Expect.fail "expected at least one starter hull"
            ]
        ]
