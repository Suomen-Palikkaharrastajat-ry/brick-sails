module GamepadTest exposing (suite)

{-| Unit tests for gamepad control in Brick Sails (`Pages.Sail`, `Main`,
`Sails.HUD`, `Sails.I18n`): steering and `combatTurnTarget` clearing, sail
hoist/reef, firing cannons, anchor, harbour trading, landing party ashore walk,
wrecked restart, help modal, WebGL-lost gating, and Shipyard start.
-}

import Expect
import Game.Gamepad as Gamepad
import Html.Attributes as Attr
import I18n exposing (Language(..))
import Main exposing (Flags, Model, Msg(..))
import Math.Vector3 as Vec3 exposing (vec3)
import Pages.Sail as Sail exposing (SailModel, SailMsg(..))
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.HUD as HUD exposing (Side(..))
import Sails.Hull as Hull
import Sails.I18n as T
import Sails.LandParty as LandParty exposing (Party(..), Stage(..))
import Sails.Physics as Physics
import Sails.Trading as Trading
import Sails.Types exposing (Island, IslandRole(..), ViewMode(..))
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
        ]
